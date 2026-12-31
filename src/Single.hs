import Xmobar

import Config
import Headphones
import Monitors
import Music
import Notifications

config :: Palette -> Config
config p =
  (baseConfig p)
    { position = TopSize C 100 24
    , fgColor = "#ffffff"
    , alpha = 233
    , border = FullB
    , textOffset = 0
    , iconOffset = 0
    , lowerOnStart = False
    , persistent = False
    , commands =
        [ Run $ XPropertyLog "_XMONAD_LOG_1"
        , Run $ XPropertyLog "_XMONAD_WINDOWS"
        , Run $ cpuBars p
        , Run memory
        , Run swapMem
        , Run $ dynNetwork p
        , Run $ Notifications "#000000" (pHigh p)
        , Run $ music p "spotify"
        , Run $ headphones p
        , Run $ weather "KBOS"
        , Run $ Date "%a %b %_d %k:%M" "date" 10
        , Run $ batt p
        , Run $ masterAlsa p
        ]
    , sepChar = "%"
    , alignSep = "}{"
    , template =
        "<hspace=5/>%_XMONAD_LOG_1% - %multicpu% %memory% %swap% %dynnetwork%"
          ++ "<hspace=20/>%_XMONAD_WINDOWS%"
          ++ "}{%notifications%%music%%headphones%"
          ++ " %weather% <fc=#FFFFCC>%date%</fc> %batt0%<hspace=5/>"
    }

main :: IO ()
main = palette >>= configFromArgs . config >>= xmobar
