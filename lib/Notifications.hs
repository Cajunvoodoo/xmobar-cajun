{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}

module Notifications (Notifications (..)) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Monad (forM_, unless, void, when)
import DBus
import DBus.Client
import Data.Char (toLower)
import Data.Int (Int32)
import Data.List (isInfixOf)
import Data.Word (Word32, Word8)
import System.IO (hPutStrLn, stderr)
import Xmobar (Exec (..))

import qualified Data.Map.Strict as Map

import Config (Font (..), fc, fnt)

data Notifications = Notifications
  { nFlashFg :: String
  -- ^ The color to flash in the foreground.
  , nFlashBg :: String
  -- ^ The color to flash in the background.
  }
  deriving (Read, Show)

data Notif = Notif
  { nApp :: String
  -- ^ The name of the app.
  , nSummary :: String
  -- ^ Notification summary.
  , nStamp :: Int
  -- ^ The image to use.
  }

data State = State
  { sNotifs :: Map.Map Word32 Notif
  -- ^ Mapping of notification id to Notif.
  , sNextId :: Word32
  , sStamp :: Int
  , sFlash :: Bool
  }

instance Exec Notifications where
  alias :: Notifications -> String
  alias _ = "notifications"

  start :: Notifications -> (String -> IO ()) -> IO ()
  start cfg cb = do
    st <- newTVarIO (State Map.empty 1 0 False)
    client <- connectSession
    reply <- requestName client "org.freedesktop.Notifications" [nameDoNotQueue]
    if reply == NamePrimaryOwner
      then
        export
          client
          objPath
          defaultInterface
            { interfaceName = iface
            , interfaceMethods =
                [ autoMethod "Notify" (notify client st)
                , autoMethod "CloseNotification" (\i -> close client st i Nothing 3)
                , autoMethod "GetCapabilities" (pure [] :: IO [String])
                , autoMethod "GetServerInformation" serverInfo
                ]
            }
      else
        hPutStrLn stderr "xmobar notifications: another notification server is running"
    renderLoop cfg st cb

objPath :: ObjectPath
objPath = "/org/freedesktop/Notifications"

iface :: InterfaceName
iface = "org.freedesktop.Notifications"

serverInfo :: IO (String, String, String, String)
serverInfo = pure ("xmobar-cajun", "cajun", "0.1", "1.2")

defaultTimeout :: Int
defaultTimeout = 10000000

notify
  :: Client
  -> TVar State
  -> String
  -> Word32
  -> String
  -> String
  -> String
  -> [String]
  -> Map.Map String Variant
  -> Int32
  -> IO Word32
notify client st app replaces _icon summary _body _actions hints timeout = do
  (i, stamp) <- atomically $ do
    s <- readTVar st
    let replacing = replaces /= 0 && Map.member replaces (sNotifs s)
        i = if replacing then replaces else sNextId s
        stamp = sStamp s + 1
    writeTVar
      st
      s
        { sNotifs = Map.insert i (Notif app summary stamp) (sNotifs s)
        , sNextId = if replacing then sNextId s else sNextId s + 1
        , sStamp = stamp
        }
    pure (i, stamp)
  void $ forkIO $ flash st stamp
  forM_ (expiry hints timeout) $ \us ->
    forkIO $ threadDelay us >> close client st i (Just stamp) 1
  pure i

expiry :: Map.Map String Variant -> Int32 -> Maybe Int
expiry hints t
  | t > 0 = Just (fromIntegral t * 1000)
  | t == 0 || critical = Nothing
  | otherwise = Just defaultTimeout
 where
  critical = (Map.lookup "urgency" hints >>= fromVariant) == Just (2 :: Word8)

flash :: TVar State -> Int -> IO ()
flash st stamp = forM_ (take 6 (cycle [True, False])) $ \on -> do
  atomically $ modifyTVar' st $ \s ->
    if sStamp s == stamp then s {sFlash = on} else s
  threadDelay 400000

close :: Client -> TVar State -> Word32 -> Maybe Int -> Word32 -> IO ()
close client st i stamp reason = do
  removed <- atomically $ do
    s <- readTVar st
    case Map.lookup i (sNotifs s) of
      Just n | maybe True (== nStamp n) stamp -> do
        writeTVar st s {sNotifs = Map.delete i (sNotifs s)}
        pure True
      _ -> pure False
  when removed $
    emit
      client
      (signal objPath iface "NotificationClosed")
        { signalBody = [toVariant i, toVariant reason]
        }

renderLoop :: Notifications -> TVar State -> (String -> IO ()) -> IO ()
renderLoop cfg st cb = go Nothing
 where
  go prev = do
    out <- atomically $ do
      o <- render cfg <$> readTVar st
      unless (Just o /= prev) retry
      pure o
    cb out
    go (Just out)

render :: Notifications -> State -> String
render cfg s = case Map.lookupMax (sNotifs s) of
  Nothing -> ""
  Just (i, n) ->
    dismiss i (highlight (glyph (nApp n) ++ " " ++ show count ++ " " ++ label n))
 where
  count = Map.size (sNotifs s)
  highlight t
    | sFlash s = fc (nFlashFg cfg ++ "," ++ nFlashBg cfg) (" " ++ t ++ " ")
    | otherwise = " " ++ t ++ " "
  label n = raw (take 50 (nApp n ++ ": " ++ nSummary n))
  raw t = "<raw=" ++ show (length t) ++ ":" ++ t ++ "/>"
  dismiss i t =
    "<action=`dbus-send --session --type=method_call --dest=org.freedesktop.Notifications "
      ++ "/org/freedesktop/Notifications org.freedesktop.Notifications.CloseNotification uint32:"
      ++ show i
      ++ "` button=1>"
      ++ t
      ++ "</action>"

glyph :: String -> String
glyph app = uncurry fnt (maybe (FontAwesome, "\xf0f3") snd (lookupApp glyphs))
 where
  lookupApp =
    foldr
      (\g acc -> if fst g `isInfixOf` map toLower app then Just g else acc)
      Nothing
  glyphs =
    [ ("firefox", (FontAwesome, "\xf269"))
    , ("chrom", (FontAwesome, "\xf268"))
    , ("slack", (FontAwesome, "\xf198"))
    , ("spotify", (FontAwesome, "\xf1bc"))
    , ("telegram", (FontAwesome, "\xf2c6"))
    , ("thunderbird", (FontAwesome, "\xf0e0"))
    , ("mail", (FontAwesome, "\xf0e0"))
    , ("steam", (FontAwesome, "\xf1b6"))
    , ("github", (FontAwesome, "\xf09b"))
    , ("discord", (FontAwesomeBrands, "\xf392"))
    ]
