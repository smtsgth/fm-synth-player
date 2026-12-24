-- | 小さな補助関数と、画面の各部で共有するもの (音名・トラックの色・楽譜エディタとアプリ本体の窓口)
module Util where

import Prelude

import Data.Array as A
import Data.Char (toCharCode)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as N
import Data.String as S
import Effect (Effect)

-- | i 番目の文字コード (範囲外なら -1)
foreign import codeAt :: Int -> String -> Int
foreign import parseFloatImpl :: String -> Number
foreign import toFixedImpl :: Int -> Number -> String
foreign import isFiniteNum :: Number -> Boolean
-- | 安定ソート (数値のキー)
-- | 安定ソート (比較関数が負・0・正の数を返す)
foreign import sortWithImpl :: forall a. (a -> a -> Number) -> Array a -> Array a
foreign import jsonStringify :: forall a. a -> String
foreign import jsonStringifyPretty :: forall a. a -> String
foreign import fromCharCodes :: Array Int -> String

-- | 文字列 → 数 (JS の parseFloat。数でなければ Nothing)
parseNum :: String -> Maybe Number
parseNum s = let x = parseFloatImpl s in if isFiniteNum x then Just x else Nothing

-- | 小数 n 桁の文字列にする (JS の toFixed)
toFixed :: Int -> Number -> String
toFixed = toFixedImpl


-- | 整数 x を lo〜hi の範囲に収める (clampI lo hi x)
clampI :: Int -> Int -> Int -> Int
clampI lo hi x = max lo (min hi x)

-- | 小数 x を lo〜hi の範囲に収める (clampN lo hi x)
clampN :: Number -> Number -> Number -> Number
clampN lo hi x = max lo (min hi x)

-- | JS の x | 0 (小数点以下切り捨て、範囲外は 0)
truncI :: Number -> Int
truncI x = fromMaybe 0 (Int.fromNumber (if x < 0.0 then N.ceil x else N.floor x))

-- | 整数 → 小数
toN :: Int -> Number
toN = Int.toNumber

-- | 小数があれば最大 3 桁、なければ整数で
fmtNum :: Number -> String
fmtNum x =
  let r = N.round (x * 1000.0) / 1000.0
  in if r == N.floor r then show (truncI r) else trimZ (toFixed 3 r)

foreign import trimZ :: String -> String

-- | 割り算の余り (常に 0 以上)
modP :: Int -> Int -> Int
modP a m = ((a `mod` m) + m) `mod` m

-- | 切り捨ての割り算 (負の数も小さい方へ)
divF :: Int -> Int -> Int
divF a b = Int.floor (toN a / toN b)

-- | 配列の i 番目 (範囲外は既定値)
at :: forall a. a -> Int -> Array a -> a
at d i xs = fromMaybe d (A.index xs i)

-- | JS の String(x) と同じ書き方
foreign import numStr :: Number -> String

-- | 文字列を UTF-8 のバイト列にする
foreign import utf8Bytes :: String -> Array Int

-- | 自動保存した曲 ({ text, dirty } の JSON) を読む。壊れていれば ok: false
foreign import readSavedSong :: String -> { ok :: Boolean, text :: String, dirty :: Boolean }

-- ================================================================== 画面の各部で共有するもの

-- | 1 オクターブの音名 (C, C#, D …)
noteNames :: Array String
noteNames = [ "C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B" ]

-- | MIDI のノート番号 → 音名とオクターブ (60 → "C4")
noteName :: Int -> String
noteName n = at "" (n `mod` 12) noteNames <> show (Int.floor (Int.toNumber n / 12.0) - 1)

-- | 画面の基調色 (css/style.css の --accent と --accent2 と同じ色) の RGB。rgb / rgba の色を作るのに使う
accentRgb :: String
accentRgb = "13, 148, 136"

accent2Rgb :: String
accent2Rgb = "217, 119, 6"

-- | RGB (例: accentRgb) から "rgb(r, g, b)" の形の色を作る
rgb :: String -> String
rgb c = "rgb(" <> c <> ")"

-- | RGB と不透明度から "rgba(r, g, b, a)" の形の色を作る
rgba :: String -> Number -> String
rgba c a = "rgba(" <> c <> ", " <> numStr a <> ")"

-- | トラック名ごとの色 (R はピンク)。A, B, … Z, A2, … の順の番号から色相をずらして決める
trackColor :: String -> String
trackColor name
  | name == "R" = "#f687b3"
  | otherwise =
      let
        n = (codeAt 0 name - toCharCode 'A') + 26 * fromMaybe 0 (Int.fromString (S.drop 1 name))
      in
        "hsl(" <> show ((n * 47 + 175) `mod` 360) <> " 70% " <> (if n `mod` 16 < 8 then "62" else "52") <> "%)"

-- | PC・マウスで押さえている鍵の色 (パートの色と区別するオレンジ)
kbdColor :: String
kbdColor = "#f6ad55"

-- | ドラム番号 → 日本語名 (Mml.drums の文字の順)
drumJa :: Array String
drumJa =
  [ "バスドラム", "スネア", "クローズHH", "オープンHH", "クラッシュ", "ライド", "ハイタム", "ミッドタム", "ロータム", "クラップ", "リム", "カウベル"
  , "フロアタム", "ハイコンガ", "ローコンガ", "タンバリン", "シェイカー", "クラベス"
  ]

-- | アプリ本体が楽譜エディタに渡す窓口
type AppApi =
  { getMML :: Effect String
  -- | 楽譜エディタで編集した結果を MML 欄に書き戻す (再生中なら止める)
  , setMML :: String -> Effect Unit
  -- | 曲の途中 (秒) から再生
  , play :: Number -> Effect Unit
  , stop :: Effect Unit
  , isPlaying :: Effect Boolean
  -- | 再生中なら曲の中の位置 (秒、ループ分は折り返す)
  , songTime :: Effect (Maybe Number)
  -- | 試聴: patch note ms pan
  , previewNote :: Int -> Int -> Int -> Int -> Effect Unit
  -- | 試聴: ドラム番号 ms
  , previewDrum :: Int -> Int -> Effect Unit
  , patchName :: Int -> Effect String
  -- | サンプル曲・ファイルを読み込んだとき
  , onSongLoaded :: Effect Unit -> Effect Unit
  }

-- | 画面の鍵盤の範囲 (MIDI ノート番号。36 = C2 から 96 = C7)。ピアノロールも同じ範囲を使う
kbdLow :: Int
kbdLow = 36

-- | 画面の鍵盤の最高音 (96 = C7)
kbdHigh :: Int
kbdHigh = 96

-- | ノート番号が黒鍵か (C から数えて 1, 3, 6, 8, 10 番目)
isBlack :: Int -> Boolean
isBlack n = A.elem (n `mod` 12) [ 1, 3, 6, 8, 10 ]

-- | 黒鍵の形: 左端を白鍵の境目から左へずらす量と、幅 (どちらも白鍵の幅に対する比)。画面の鍵盤とピアノロールで共通
blackKeyShift :: Number
blackKeyShift = 0.32

blackKeyWidth :: Number
blackKeyWidth = 0.64
