{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module AutoWeather (AutoWeather (..)) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Control.Monad.IO.Class (MonadIO, liftIO)
import DBus
import DBus.Client
import Data.FileEmbed (embedFile)
import Data.List (sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Time
  ( NominalDiffTime
  , UTCTime
  , defaultTimeLocale
  , diffUTCTime
  , getCurrentTime
  , parseTimeM
  )
import Data.Word (Word32)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)
import Xmobar (Exec (..), Station)
import Xmobar.Plugins.Monitors.Common
  ( Monitor
  , getArgvs
  , io
  , parseOptsWith
  , runM
  , runP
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

data AutoWeather = AutoWeather
  { awSkyConditions :: [(String, String)]
  -- ^ The 'SkyConditionS' replacement strings.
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
  start (AutoWeather sks args r fallback) cb = do
    opts <- parseOptsWith options defaultOpts (getArgvs args)
    runM
      args
      weatherConfig
      (\_ -> pickReport fallback >>= formatWeather opts sks)
      r
      cb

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
-- the fallback station if none is found.
pickReport :: Station -> Monitor [WeatherInfo]
pickReport fallback = do
  loc <- io (try locate :: IO (Either SomeException Coord))
  case loc of
    Left e -> do
      io $ logMsg ("location failed, using " ++ fallback ++ ": " ++ show e)
      fetchReport fallback
    Right here -> do
      found <-
        io $ firstFresh here
            (take 10 (sortOn (distanceKm here . wsCoord) stations))
      case found of
        Just (station, report) -> do
          io $
            logMsg ( printf "selected %s (%.1f km) for %.4f,%.4f"
                  (wsCode station)
                  (distanceKm here (wsCoord station))
                  (cLat here)
                  (cLon here)
              )
          pure report
        Nothing -> do
          io $ logMsg ("no working station nearby, using " ++ fallback)
          fetchReport fallback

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
      logMsg ( printf "skipped %s (%.1f km): %s"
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
