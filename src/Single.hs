import Xmobar

import Config
import Monitors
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
        , Run $ cpuBars p
        , Run memory
        , Run swapMem
        , Run $ dynNetwork p
        , Run $ Notifications "#000000" (pHigh p)
        , Run $ weather "KBOS" p
        , Run $ Date "%a %b %_d %k:%M" "date" 10
        , Run $ batt p
        , Run $ masterAlsa p
        ]
    , sepChar = "%"
    , alignSep = "}{"
    , template =
        "<hspace=5/>%_XMONAD_LOG_1% - %multicpu% %memory% %swap% %dynnetwork%"
          ++ "}%notifications%{"
          ++ " %KBOS% <fc=#FFFFCC>%date%</fc> %batt0%"
    }

main :: IO ()
main = palette >>= configFromArgs . config >>= xmobar
