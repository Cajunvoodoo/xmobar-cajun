module Config
  ( Palette (..)
  , palette
  , baseConfig
  , Font (..)
  , fnt
  , fc
  , (<~>)
  , mkArgs
  )
where

import Xmobar

import Paths_xmobar_cajun (getDataDir)

data Palette = Palette
  { pNormal :: String
  , pLow :: String
  , pHigh :: String
  , pFont :: String
  , pBorder :: String
  , pForeground :: String
  , pBackground :: String
  , pAlpha :: Int
  , pIconRoot :: String
  }

data Font = FontAwesome | WeatherIcons | FontAwesomeBrands
  deriving (Show, Eq, Enum, Bounded)

fontName :: Font -> String
fontName FontAwesome = "FontAwesome 9"
fontName WeatherIcons = "Weather Icons 10"
fontName FontAwesomeBrands = "Font Awesome 7 Brands 9"

fnt :: Font -> String -> String
fnt f thing = "<fn=" ++ show (fromEnum f + 1) ++ ">" ++ thing ++ "</fn>"

fc :: String -> String -> String
fc color thing = "<fc=" ++ color ++ ">" ++ thing ++ "</fc>"

zenburnRed :: String
zenburnRed = "#CC9393"

zenburnFg :: String
zenburnFg = "#989890"

palette :: IO Palette
palette = do
  dataDir <- getDataDir
  pure
    Palette
      { pNormal = zenburnFg
      , pLow = "darkseagreen4"
      , pHigh = zenburnRed
      , pFont = "TX-02 Regular 9"
      , pBorder = "#000000"
      , pForeground = zenburnFg
      , pBackground = "#000000"
      , pAlpha = 255
      , pIconRoot = dataDir ++ "/icons/dark"
      }

baseConfig :: Palette -> Config
baseConfig p =
  defaultConfig
    { font = pFont p
    , borderColor = pBorder p
    , fgColor = pForeground p
    , bgColor = pBackground p
    , additionalFonts = map fontName [minBound ..]
    , textOffsets = [0, -2]
    , border = NoBorder
    , alpha = pAlpha p
    , overrideRedirect = True
    , lowerOnStart = True
    , hideOnStart = False
    , allDesktops = True
    , persistent = True
    , sepChar = "|"
    , alignSep = "{}"
    , iconRoot = pIconRoot p
    }

(<~>) :: Palette -> [String] -> [String]
(<~>) p args =
  args ++ ["--low", pLow p, "--normal", pNormal p, "--high", pHigh p]

mkArgs :: Palette -> [String] -> [String] -> [String]
mkArgs p args extra = concat [p <~> args, ["--"], extra]
