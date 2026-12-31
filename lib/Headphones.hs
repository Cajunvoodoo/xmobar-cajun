{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Headphones (Headphones (..), headphones) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forever)
import DBus
import DBus.Client
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Word (Word8)
import Xmobar (Exec (..))

import qualified Data.Map.Strict as Map

import Config (Font (..), Palette (..), fc, fnt)

data Headphones = Headphones
  { hLowColor :: String
  , hLowThreshold :: Int
  , hInterval :: Int
  }
  deriving (Read, Show)

instance Exec Headphones where
  alias :: Headphones -> String
  alias _ = "headphones"

  start :: Headphones -> (String -> IO ()) -> IO ()
  start cfg cb = do
    client <- connectSystem
    forever $ do
      pct <- battery client
      cb (maybe "" (render cfg) pct)
      threadDelay (hInterval cfg * 1000000)

headphones :: Palette -> Headphones
headphones p = Headphones (pHigh p) 20 10

type Interfaces = Map.Map String (Map.Map String Variant)

-- | Query the battery level from DBus from the first attached device claiming
-- to be a headphone or headset.
battery :: Client -> IO (Maybe Word8)
battery client = do
  r <- try @SomeException (call_ client managedObjects)
  pure $ case r of
    Right ret -> do
      body <- listToMaybe (methodReturnBody ret)
      objs <- fromVariant @(Map.Map ObjectPath Interfaces) body
      listToMaybe (mapMaybe headphoneBattery (Map.elems objs))
    Left _ -> Nothing
 where
  managedObjects =
    (methodCall "/" "org.freedesktop.DBus.ObjectManager" "GetManagedObjects")
      { methodCallDestination = Just "org.bluez"
      }

headphoneBattery :: Interfaces -> Maybe Word8
headphoneBattery ifaces = do
  dev <- Map.lookup "org.bluez.Device1" ifaces
  bat <- Map.lookup "org.bluez.Battery1" ifaces
  icon <- prop @String "Icon" dev
  connected <- prop @Bool "Connected" dev
  if connected && icon `elem` ["audio-headphones", "audio-headset"]
    then prop "Percentage" bat
    else Nothing
 where
  prop :: (IsVariant a) => String -> Map.Map String Variant -> Maybe a
  prop k m = Map.lookup k m >>= fromVariant

render :: Headphones -> Word8 -> String
render cfg pct = " " ++ fnt FontAwesome "\xf025" ++ " " ++ colored
 where
  label = show pct ++ "%"
  colored
    | fromIntegral pct <= hLowThreshold cfg = fc (hLowColor cfg) label
    | otherwise = label
