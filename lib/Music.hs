{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Music (Music (..), music) where

import Control.Exception (SomeException, try)
import DBus
import DBus.Client
import Xmobar (Exec (..), Monitors (..))

import Config (Font (..), Palette, fnt, mkArgs)

data Music = Music String Monitors
  deriving (Read, Show)

instance Exec Music where
  alias :: Music -> String
  alias _ = "music"

  start :: Music -> (String -> IO ()) -> IO ()
  start (Music player m) cb = do
    client <- connectSession
    start m $ \out -> do
      playing <- isPlaying client player
      cb (if playing then out else "")

music :: Palette -> String -> Music
music p player =
  Music player $
    Mpris2
      player
      ( mkArgs
          p
          [ "--template"
          , " " ++ fnt FontAwesome "\xf001" ++ " <artist> - <title>"
          , "--maxwidth"
          , "30"
          , "--maxwidthellipsis"
          , "…"
          , "--nastring"
          , ""
          ]
          []
      )
      10

isPlaying :: Client -> String -> IO Bool
isPlaying client player = do
  r <- try @SomeException (getPropertyValue @String client status)
  case r of
    Right (Right "Playing") -> pure True
    _ -> pure False
 where
  status = (methodCall objPath iface "PlaybackStatus")
      { methodCallDestination = Just dest }
  objPath = "/org/mpris/MediaPlayer2"
  iface = "org.mpris.MediaPlayer2.Player"
  dest = busName_ ("org.mpris.MediaPlayer2." ++ player)
