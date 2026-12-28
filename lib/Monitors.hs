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
weather :: Station -> AutoWeather
weather fallback =
  AutoWeather
    skyConditions
    temperatureColors
    [ "-t"
    , fnt WeatherIcons "<skyConditionS>" ++ " <tempF>°F <windMph>MPH <weather>"
    , "--"
    , "-w"
    , ""
    ]
    18000
    fallback

skyConditions :: [SkyCondition]
skyConditions =
  [ SkyCondition "" "\xf054" "\xf054"
  , SkyCondition "clear" "\xf00d" "\xf02e"
  , SkyCondition "sunny" "\xf00d" "\xf02e"
  , SkyCondition "fair" "\xf00d" "\xf02e"
  , SkyCondition "mostly clear" "\xf00c" "\xf083"
  , SkyCondition "mostly sunny" "\xf00c" "\xf083"
  , SkyCondition "partly sunny" "\xf00c" "\xf083"
  , SkyCondition "obscured" "\xf063" "\xf063"
  , SkyCondition "fog" "\xf014" "\xf04a"
  , SkyCondition "foggy" "\xf014" "\xf04a"
  , SkyCondition "cloudy" "\xf041" "\xf041"
  , SkyCondition "overcast" "\xf041" "\xf041"
  , SkyCondition "partly cloudy" "\xf083" "\xf031"
  , SkyCondition "mostly cloudy" "\xf013" "\xf013"
  , SkyCondition "considerable cloudiness" "\xf002" "\xf031"
  , SkyCondition "light rain" "\xf01c" "\xf039"
  , SkyCondition "rain" "\xf019" "\xf036"
  , SkyCondition "ice crystals" "\xf077" "\xf077"
  , SkyCondition "light snow" "\xf01b" "\xf038"
  , SkyCondition "snow" "\xf01b" "\xf038"
  ]

temperatureColors :: [TemperatureColor]
temperatureColors =
  [ TemperatureColor 0 "#b3e5fc" -- light icy blue
  , TemperatureColor 32 "#4fa3e0" -- cold blue
  , TemperatureColor 65 "#e6e6e6" -- mild, near white
  , TemperatureColor 80 "#ffb74d" -- warm orange
  , TemperatureColor 95 "#ff5a4f" -- hot red
  ]
