-- | メインスレッドと音源ワークレットのあいだでやりとりする値
-- |
-- | どれも構造化複製 (postMessage) でそのまま送れる普通のオブジェクトになる。
module Synth.Types
  ( EngineEvent
  , Msg(..)
  , Options
  , numVoices
  ) where

import Presets (Patch)

-- | ボイスの数 (0〜111 メロディ、112〜135 リズムトラック、136〜151 鍵盤・ドラムパッド)
numVoices :: Int
numVoices = 152

-- | 発音・消音の予約。t はサンプルフレーム (0 なら届いたらすぐ)。
-- | on が false (消音) のときは v だけを見る
type EngineEvent = { t :: Number, on :: Boolean, v :: Int, note :: Int, gain :: Number, pan :: Int, patch :: Int }

data Msg
  = SetPatch Int Patch -- ^ 音色の登録・更新 (鳴っているボイスにも反映)
  | SetPatches (Array Patch) -- ^ 音色をすべて入れ替え
  | Events (Array EngineEvent) -- ^ 予約を足す
  | Stop (Array Int) -- ^ 指定ボイスの予約を破棄してリリース
  | Panic -- ^ 全予約破棄・全ボイス即停止

-- | ワークレットを作るときに渡す初期値 (WAV 書き出しでは曲全体の予約も渡す)
type Options = { patches :: Array Patch, events :: Array EngineEvent }
