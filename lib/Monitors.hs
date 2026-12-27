module Monitors
  ( cpuBars
  , memory
  , swapMem
  , dynNetwork
  , masterAlsa
  , batt
  , weather
  )
where

import Xmobar (Monitors (..), Station)

import AutoWeather
import Config

cpuBars :: Palette -> Monitors
cpuBars p =
  MultiCpu
    ( mkArgs
        p
        [ "--template"
        , "Cpu: <total>%  <autoipat> "
        , "-L"
        , "50"
        , "-H"
        , "85"
        , "-W"
        , "10"
        , "-w"
        , "2" -- Number of spaces
        ]
        [ "--fallback-icon-pattern"
        , "<icon=load_%%.xpm/>"
        , "--contiguous-icons"
        ]
    )
    10

memory :: Monitors
memory =
  Memory
    [ "-t"
    , "Mem: <used>/<total>GB"
    , "-p"
    , "2"
    , "-W"
    , "4"
    , "-d"
    , "1"
    , "--"
    , "--scale"
    , "1024"
    ]
    20

swapMem :: Monitors
swapMem =
  Swap
    [ "-t"
    , "Swap: <usedratio>%"
    , "-p"
    , "3"
    , "-m"
    , "2"
    , "-d" -- decimal digits
    , "1"
    , "-L"
    , "0"
    , "-H"
    , "50"
    , "--"
    , "--scale"
    , "1024"
    ]
    20

dynNetwork :: Palette -> Monitors
dynNetwork p =
  DynNetwork
    ( p
        <~> [ "-t"
            , concat
                [ fnt FontAwesome "↓ "
                , "<rx>"
                , fnt FontAwesome " ↑ "
                , "<tx>"
                ]
            , "-L"
            , "20"
            , "-H"
            , "1024000"
            , "-m" -- min width
            , "5"
            , "-W"
            , "10"
            , "-S"
            , "True" -- display units
            , "-x"
            , "[OFFLINE]" -- When monitor unavail
            ]
    )
    10

masterAlsa :: Palette -> Monitors
masterAlsa p =
  Alsa
    "default"
    "Master"
    [ "-t"
    , "<status> <volume>"
    , "--"
    , "-C"
    , pForeground p
    , "-c"
    , "#8b4726"
    , "-O"
    , fnt FontAwesome "\xf025"
    , "-o"
    , fnt FontAwesome "\xf131"
    ]

batt :: Palette -> Monitors
batt p =
  BatteryN
    ["BAT0"]
    [ "-t"
    , "<acstatus> <left>"
    , "-S" -- dont show percent
    , "Off"
    , "-d" -- decimal digits
    , "0"
    , "-m" -- min percent
    , "2"
    , "-L" -- low threshold
    , "10"
    , "-H" -- high threshold
    , "90"
    , "-p"
    , "3"
    , "--low"
    , pHigh p
    , "--normal"
    , pNormal p
    , "--high"
    , pLow p
    , "--"
    , "-P"
    , "-a"
    , "notify-send -u critical 'Battery running out!!!!!!'"
    , "-A"
    , "7"
    , "-i"
    , fnt FontAwesome "\9211"
    , "-O"
    , fnt FontAwesome " \9211" ++ " <timeleft> <watts>"
    , "-o"
    , fnt FontAwesome " 🔋" ++ " <timeleft> <watts>"
    , "-H"
    , "10"
    , "-L"
    , "7"
    , "-h"
    , pHigh p
    , "-l"
    , pLow p
    ]
    50
    "batt0"

-- https://erikflowers.github.io/weather-icons/
weather :: Station -> Palette -> AutoWeather
weather fallback p =
  AutoWeather
    [ ("", "\xf054")
    , ("clear", "\xf00d")
    , ("sunny", "\xf00d")
    , ("fair", "\xf00d")
    , ("mostly clear", "\xf00c")
    , ("mostly sunny", "\xf00c")
    , ("partly sunny", "\xf00c")
    , ("obscured", "\xf063")
    , ("fog", "\xf014")
    , ("foggy", "\xf014")
    , ("cloudy", "\xf041")
    , ("overcast", "\xf041")
    , ("partly cloudy", "\xf083")
    , ("mostly cloudy", "\xf013")
    , ("considerable cloudiness", "\xf002")
    , ("light rain", "\xf01c")
    , ("rain", "\xf019")
    , ("ice crystals", "\xf077")
    , ("light snow", "\xf01b")
    , ("snow", "\xf01b")
    ]
    [ "-t"
    , fnt WeatherIcons "<skyConditionS>" ++ " <tempF>°F <windMph>MPH <weather>"
    , "-L" -- low threshold
    , "32"
    , "-H" -- high threshold
    , "80"
    , "--low"
    , lowThresColor
    , "--normal"
    , pNormal p
    , "--high"
    , pHigh p
    , "--"
    , "-w"
    , ""
    ]
    18000
    fallback
 where
  lowThresColor = "#5D93A7" -- muted cool blue
