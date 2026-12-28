{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module AutoWeather
  ( AutoWeather (..)
  , SkyCondition (..)
  , TemperatureColor (..)
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import DBus
import DBus.Client
import Data.FileEmbed (embedFile)
import Data.List (find, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Time
  ( NominalDiffTime
  , UTCTime
  , defaultTimeLocale
  , diffUTCTime
  , getCurrentTime
  , parseTimeM
  , utctDay
  , utctDayTime
  )
import Data.Time.Calendar.OrdinalDate (toOrdinalDate)
import Data.Word (Word32)
import Numeric (readHex)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)
import Xmobar (Exec (..), Station)
import Xmobar.Plugins.Monitors.Common
  ( MConfig (highColor, lowColor, normalColor)
  , Monitor
  , getArgvs
  , io
  , parseOptsWith
  , runM
  , runP
  , setConfigValue
  )
import Xmobar.Plugins.Monitors.Weather
  ( WeatherInfo (..)
  , defaultOpts
  , formatWeather
  , getData
  , options
  , parseData
  , weatherConfig
  )

import qualified Data.ByteString.Char8 as B

-- WARNING: A lot of this is slop. Don't expect anything good here. Do not
-- expect it to work perfectly, and do not expect the cleanest solutions.

-- | A latitude and longitude, in decimal degrees.
data Coord = Coord
  { cLat :: Double
  , cLon :: Double
  }

-- | A weather station from the NOAA station list.
data WeatherStation = WeatherStation
  { wsCode :: Station
  -- ^ The station's ICAO code.
  , wsCoord :: Coord
  -- ^ Where the station is.
  }

-- | A sky condition and the symbols shown for it by day and by night.
data SkyCondition = SkyCondition
  { condition :: String
  -- ^ The condition as the weather report spells it, in lower case.
  , daySymbol :: String
  -- ^ The symbol shown while the sun is up.
  , nightSymbol :: String
  -- ^ The symbol shown while the sun is down.
  }
  deriving (Read, Show)

-- | A point on the temperature gradient. Temperatures between two points get a
-- color blended between theirs; temperatures beyond the ends get the nearest
-- end's color.
data TemperatureColor = TemperatureColor
  { fahrenheit :: Int
  -- ^ The temperature, in degrees Fahrenheit.
  , color :: String
  -- ^ The color at that temperature, as @#rrggbb@.
  }
  deriving (Read, Show)

data AutoWeather = AutoWeather
  { awSkyConditions :: [SkyCondition]
  -- ^ The 'SkyConditionS' replacement symbols.
  , awTemperatureColors :: [TemperatureColor]
  -- ^ The gradient used to color the temperature.
  , awArgs :: [String]
  -- ^ The weather monitor's arguments.
  , awRate :: Int
  -- ^ The update rate, in tenths of a second.
  , awFallback :: Station
  -- ^ The station to use when no nearby station works.
  }
  deriving (Read, Show)

instance Exec AutoWeather where
  alias _ = "weather"
  start (AutoWeather sks colors args r fallback) cb = do
    opts <- parseOptsWith options defaultOpts (getArgvs args)
    runM args weatherConfig (\_ -> update opts) r cb
   where
    update opts = do
      (location, report) <- pickReport fallback
      now <- io getCurrentTime
      let night = maybe False (isNight now) location
          symbol sk = if night then nightSymbol sk else daySymbol sk
      colorTemperature colors report
      formatWeather opts [(condition sk, symbol sk) | sk <- sks] report

-- | Set the monitor's colors to the gradient color for the report's
-- temperature, so 'formatWeather' colors @<tempF>@ and @<tempC>@ with it.
colorTemperature :: [TemperatureColor] -> [WeatherInfo] -> Monitor ()
colorTemperature colors [wi] =
  forM_ (temperatureColor colors (tempF wi)) $ \c ->
    mapM_ (setConfigValue (Just c)) [lowColor, normalColor, highColor]
colorTemperature _ _ = pure ()

-- | The gradient color for a temperature, in degrees Fahrenheit.
temperatureColor :: [TemperatureColor] -> Int -> Maybe String
temperatureColor colors t = case sortOn fahrenheit colors of
  [] -> Nothing
  sorted@(coldest : _) -> case break ((> t) . fahrenheit) sorted of
    ([], _) -> Just (color coldest)
    (below, []) -> Just (color (last below))
    (below, warmer : _) ->
      let colder = last below
          position =
            fromIntegral (t - fahrenheit colder)
              / fromIntegral (fahrenheit warmer - fahrenheit colder)
       in blendColors position (color colder) (color warmer)

-- | Blend two @#rrggbb@ colors: position 0 gives the first, 1 the second.
blendColors :: Double -> String -> String -> Maybe String
blendColors position from to = do
  fromChannels <- rgbChannels from
  toChannels <- rgbChannels to
  case zipWith mix fromChannels toChannels of
    [r, g, b] -> Just (printf "#%02x%02x%02x" r g b)
    _ -> Nothing
 where
  mix a z = round (fromIntegral a + position * fromIntegral (z - a)) :: Int

-- | The red, green and blue channels of a @#rrggbb@ color.
rgbChannels :: String -> Maybe [Int]
rgbChannels ['#', r1, r2, g1, g2, b1, b2] =
  mapM channel [[r1, r2], [g1, g2], [b1, b2]]
 where
  channel hex = case readHex hex of
    [(v, "")] -> Just v
    _ -> Nothing
rgbChannels _ = Nothing

-- | The sun's elevation (in degrees) at which it counts as set: the top of the
-- sun touching the horizon, allowing for atmospheric refraction.
sunsetElevation :: Double
sunsetElevation = -0.833

-- | Whether the sun is down at a time and place.
isNight :: UTCTime -> Coord -> Bool
isNight time place = solarElevation time place < sunsetElevation

-- | The sun's elevation above the horizon (in degrees) at a time and place,
-- from NOAA's general solar position equations.
solarElevation :: UTCTime -> Coord -> Double
solarElevation time (Coord lat lon) =
  degrees
    ( asin
        ( sin (radians lat) * sin declination
            + cos (radians lat) * cos declination * cos (radians hourAngle)
        )
    )
 where
  (_, dayOfYear) = toOrdinalDate (utctDay time)
  minutes = realToFrac (utctDayTime time) / 60 :: Double
  -- The fractional year, in radians.
  y = 2 * pi / 365 * (fromIntegral (dayOfYear - 1) + (minutes / 60 - 12) / 24)
  -- The equation of time, in minutes.
  equationOfTime =
    229.18
      * ( 0.000075
            + 0.001868 * cos y
            - 0.032077 * sin y
            - 0.014615 * cos (2 * y)
            - 0.040849 * sin (2 * y)
        )
  -- The solar declination, in radians.
  declination =
    0.006918
      - 0.399912 * cos y
      + 0.070257 * sin y
      - 0.006758 * cos (2 * y)
      + 0.000907 * sin (2 * y)
      - 0.002697 * cos (3 * y)
      + 0.00148 * sin (3 * y)
  trueSolarMinutes = minutes + equationOfTime + 4 * lon
  hourAngle = trueSolarMinutes / 4 - 180
  radians = (* (pi / 180))
  degrees = (* (180 / pi))

-- | Microseconds to wait between checks for a GeoClue location.
locationPollDelay :: Int
locationPollDelay = 500000

-- | How many times to check for a GeoClue location before giving up.
locationPollAttempts :: Int
locationPollAttempts = 60

-- | Maximum age of an observation. Stations exceeding this limit are skipped.
maxReportAge :: NominalDiffTime
maxReportAge = 3 * 60 * 60

-- | Helper to log a message to stderr.
logMsg :: String -> IO ()
logMsg = hPutStrLn stderr . ("autoweather: " ++)

-- | Get the report of the closest weather station with a fresh report, using
-- the fallback station if none is found. Also gives the reporting station's
-- location, if known.
pickReport :: Station -> Monitor (Maybe Coord, [WeatherInfo])
pickReport fallback = do
  loc <- io (try locate :: IO (Either SomeException Coord))
  case loc of
    Left e -> do
      io $ logMsg ("location failed, using " ++ fallback ++ ": " ++ show e)
      fallbackReport
    Right here -> do
      found <-
        io $
          firstFresh
            here
            (take 10 (sortOn (distanceKm here . wsCoord) stations))
      case found of
        Just (station, report) -> do
          io $
            logMsg
              ( printf
                  "selected %s (%.1f km) for %.4f,%.4f"
                  (wsCode station)
                  (distanceKm here (wsCoord station))
                  (cLat here)
                  (cLon here)
              )
          pure (Just (wsCoord station), report)
        Nothing -> do
          io $ logMsg ("no working station nearby, using " ++ fallback)
          fallbackReport
 where
  fallbackReport = do
    report <- fetchReport fallback
    pure (wsCoord <$> find ((== fallback) . wsCode) stations, report)

-- | Find the first station whose report parses and is recent enough.
firstFresh
  :: Coord -> [WeatherStation] -> IO (Maybe (WeatherStation, [WeatherInfo]))
firstFresh _ [] = pure Nothing
firstFresh here (station : rest) = do
  report <- fetchReport (wsCode station)
  now <- getCurrentTime
  case checkReport now report of
    Right () -> pure (Just (station, report))
    Left reason -> do
      logMsg
        ( printf
            "skipped %s (%.1f km): %s"
            (wsCode station)
            (distanceKm here (wsCoord station))
            reason
        )
      firstFresh here rest

-- | Download and parse a station's report.
fetchReport :: (MonadIO m) => Station -> m [WeatherInfo]
fetchReport station = liftIO (getData station >>= runP parseData)

-- | Check that a report parsed and that its observation is recent.
checkReport :: UTCTime -> [WeatherInfo] -> Either String ()
checkReport now [wi] = case observedAt wi of
  Nothing -> Left ("unreadable observation time " ++ stamp)
  Just t
    | diffUTCTime now t > maxReportAge -> Left ("observation from " ++ stamp)
    | otherwise -> Right ()
 where
  stamp = year wi ++ "." ++ month wi ++ "." ++ day wi ++ " " ++ hour wi
checkReport _ _ = Left "unparseable report"

-- | The time of a report's observation, in UTC.
observedAt :: WeatherInfo -> Maybe UTCTime
observedAt wi =
  parseTimeM
    True
    defaultTimeLocale
    "%Y %m %d %H:%M"
    (unwords [year wi, month wi, day wi, hour wi])

-- | Get the current location from the GeoClue2 dbus server.
locate :: IO Coord
locate = bracket connectSystem disconnect $ \c -> do
  reply <-
    call_
      c
      ( geoCall
          "/org/freedesktop/GeoClue2/Manager"
          "org.freedesktop.GeoClue2.Manager"
          "GetClient"
      )
  client <-
    maybe
      (fail "GetClient returned no client")
      pure
      (fromVariant =<< listToMaybe (methodReturnBody reply))
  let clientProp = geoCall client "org.freedesktop.GeoClue2.Client"
  _ <- setPropertyValue c (clientProp "DesktopId") ("xmobar" :: String)
  _ <- setPropertyValue c (clientProp "RequestedAccuracyLevel") (4 :: Word32)
  _ <- call_ c (clientProp "Start")
  path <- waitLocation c (clientProp "Location") locationPollAttempts
  _ <- call c (clientProp "Stop")
  let locProp = geoCall path "org.freedesktop.GeoClue2.Location"
  lat <- getPropertyValue c (locProp "Latitude")
  lon <- getPropertyValue c (locProp "Longitude")
  either (fail . show) pure (Coord <$> lat <*> lon)
 where
  waitLocation _ _ 0 = fail "timed out waiting for a location"
  waitLocation c prop n = do
    p <- getPropertyValue c prop
    case p of
      Right path | path /= "/" -> pure path
      _ -> threadDelay locationPollDelay >> waitLocation c prop (n - 1)

geoCall :: ObjectPath -> InterfaceName -> MemberName -> MethodCall
geoCall path iface member =
  (methodCall path iface member)
    { methodCallDestination = Just "org.freedesktop.GeoClue2"
    }

-- | List of weather stations and the lat long coords.
stations :: [WeatherStation]
stations = mapMaybe parseLine (B.lines $(embedFile "data/nsd_cccc.txt"))

parseLine :: B.ByteString -> Maybe WeatherStation
parseLine l = case B.split ';' (B.filter (/= '\r') l) of
  (code : _ : _ : _ : _ : _ : _ : lat : lon : _) ->
    WeatherStation (B.unpack code) <$> (Coord <$> coord lat <*> coord lon)
  _ -> Nothing

-- | Obtain a decimal coordinate from a latitude or longitude.
coord :: B.ByteString -> Maybe Double
coord s = do
  (body, hemi) <- B.unsnoc s
  parts <- mapM readPart (B.split '-' body)
  let v = sum (zipWith (/) (map fromIntegral parts) [1, 60, 3600])
  case hemi of
    'N' -> Just v
    'E' -> Just v
    'S' -> Just (negate v)
    'W' -> Just (negate v)
    _ -> Nothing
 where
  readPart p = case B.readInt p of
    Just (n, rest) | B.null rest -> Just (n :: Int)
    _ -> Nothing

-- | Obtain the distance in kilometers between two latlong points.
distanceKm :: Coord -> Coord -> Double
distanceKm (Coord la1 lo1) (Coord la2 lo2) = 2 * 6371 * asin (sqrt a)
 where
  rad = (* (pi / 180))
  dLa = rad (la2 - la1)
  dLo = rad (lo2 - lo1)
  a =
    sin (dLa / 2) ^ (2 :: Int)
      + cos (rad la1) * cos (rad la2) * sin (dLo / 2) ^ (2 :: Int)
