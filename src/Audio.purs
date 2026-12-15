-- | オーディオグラフと音源ワークレット (js/fm-worklet.js) への接続
module Audio where

import Prelude

import Data.Nullable (Nullable)
import Effect (Effect)
import Presets (Patch)
import Web.Dom (Blob)

-- | ワークレットへ送る音色 (JS のオブジェクト)
foreign import data JSPatch :: Type
-- | オシロスコープ用の波形 (Float32Array)
foreign import data SampleBuf :: Type

-- | ワークレットへ送るイベント。t はサンプルフレーム (0 は即時)。WAV 書き出しでは秒
type EngineEvent = { t :: Number, on :: Boolean, v :: Int, note :: Int, gain :: Number, pan :: Int, patch :: Int }

-- | 保存データから読んだ音色 (数でないもの・無いものは NaN、am は -1 / 0 / 1)
type LooseOp =
  { ar :: Number, dr :: Number, sr :: Number, rr :: Number, sl :: Number, tl :: Number, ks :: Number, mul :: Number, dt :: Number, am :: Int, wave :: Number }

type LoosePatch =
  { name :: String, alg :: Number, fb :: Number, freq :: Number, pmd :: Number, amd :: Number, start :: Number, time :: Number
  , ops :: Array LooseOp, note :: Number, pan :: Number }

foreign import patchToJS :: Boolean -> Patch -> JSPatch
foreign import ensureImpl :: Effect (Array JSPatch) -> Effect Number -> Effect Unit -> (String -> Effect Unit) -> Effect Unit -> Effect Unit
foreign import postEvents :: Array EngineEvent -> Effect Unit
foreign import postPatch :: Int -> JSPatch -> Effect Unit
foreign import postPatches :: Array JSPatch -> Effect Unit
foreign import postStop :: Array Int -> Effect Unit
foreign import postPanic :: Effect Unit
foreign import currentTime :: Effect Number
foreign import sampleRate :: Effect Number
foreign import audioState :: Effect String
foreign import hasNode :: Effect Boolean
foreign import setMasterGain :: Number -> Effect Unit
foreign import scopeData :: Effect (Nullable SampleBuf)
foreign import bufLength :: SampleBuf -> Int
foreign import bufAt :: SampleBuf -> Int -> Number
foreign import renderWavImpl :: Array JSPatch -> Array EngineEvent -> Number -> Number -> (Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
foreign import parseLooseBank :: String -> Nullable (Array (Nullable LoosePatch))
foreign import stringifyBank :: Array JSPatch -> Boolean -> String
