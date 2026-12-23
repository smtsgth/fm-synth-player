-- | 楽譜の記号用フォント (SMuFL の Bravura から使う記号だけを取り出して埋め込んだもの。SIL OFL 1.1)
-- |
-- | OS のフォントに頼ると、環境によって音部記号・臨時記号・休符の字形が変わってしまうため。
-- | 記号は SMuFL の符号位置で指定する。大きさはフォントサイズ = 五線の間隔 × 4。
module Score.Editor.Font where

import Prelude

import Effect (Effect)

foreign import loadGlyphFontImpl :: Effect Unit -> Effect Unit

-- | フォントを読み込む。読み込めたら onLoaded を呼ぶ (再描画のため)
loadGlyphFont :: Effect Unit -> Effect Unit
loadGlyphFont = loadGlyphFontImpl

-- | 記号用フォントの指定 (読み込み前は代わりのフォントで描かれる)
glyphFontSpec :: Number -> String
glyphFontSpec ls = show (ls * 4.0) <> "px ScoreGlyphs, Bravura, \"Noto Music\", serif"

-- | ト音記号 (SMuFL の文字。音楽記号用フォント ScoreGlyphs の U+E050)
gClef :: String
gClef = "\xE050"

-- | ヘ音記号 (U+E062)
fClef :: String
fClef = "\xE062"

-- | ♭ (U+E260)
flatG :: String
flatG = "\xE260"

-- | ♮ (U+E261)
naturalG :: String
naturalG = "\xE261"

-- | ♯ (U+E262)
sharpG :: String
sharpG = "\xE262"

-- | 全音符の符頭 (U+E0A2)
headWhole :: String
headWhole = "\xE0A2"

-- | 2 分音符の符頭 (白抜き。U+E0A3)
headHalf :: String
headHalf = "\xE0A3"

-- | 4 分音符以下の符頭 (黒。U+E0A4)
headBlack :: String
headBlack = "\xE0A4"

-- | 休符 (typ は 1, 2, 4, 8, 16, 32, 64)
restG :: Int -> String
restG typ = case typ of
  1 -> "\xE4E3"
  2 -> "\xE4E4"
  4 -> "\xE4E5"
  8 -> "\xE4E6"
  16 -> "\xE4E7"
  32 -> "\xE4E8"
  _ -> "\xE4E9"

-- | 符尾 (typ は 8, 16, 32, 64。up は符幹が上向き)
flagG :: Int -> Boolean -> String
flagG typ up = case typ of
  8 -> if up then "\xE240" else "\xE241"
  16 -> if up then "\xE242" else "\xE243"
  32 -> if up then "\xE244" else "\xE245"
  _ -> if up then "\xE246" else "\xE247"

-- | 拍子記号の数字
digitsG :: Int -> String
digitsG n = go n ""
  where
  go k acc
    | k < 10 = glyph k <> acc
    | otherwise = go (k / 10) (glyph (k `mod` 10) <> acc)
  glyph d = case d of
    0 -> "\xE080"
    1 -> "\xE081"
    2 -> "\xE082"
    3 -> "\xE083"
    4 -> "\xE084"
    5 -> "\xE085"
    6 -> "\xE086"
    7 -> "\xE087"
    8 -> "\xE088"
    _ -> "\xE089"
