-- | 画面の各部で共有するもの (トラックの色・音名・楽譜エディタとアプリ本体の窓口)
module Common where

import Prelude

import Data.Int as Int
import Data.Maybe (Maybe, fromMaybe)
import Data.String as S
import Effect (Effect)
import Util (at, codeAt)

-- | 1 オクターブの音名 (C, C#, D …)
noteNames :: Array String
noteNames = [ "C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B" ]

-- | MIDI のノート番号 → 音名とオクターブ (60 → "C4")
noteName :: Int -> String
noteName n = at "" (n `mod` 12) noteNames <> show (Int.floor (Int.toNumber n / 12.0) - 1)

-- | トラック名ごとの色 (R はピンク)
trackColor :: String -> String
trackColor name
  | name == "R" = "#f687b3"
  | otherwise =
      let
        n = (codeAt 0 name - 65) + 26 * fromMaybe 0 (Int.fromString (S.drop 1 name))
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
