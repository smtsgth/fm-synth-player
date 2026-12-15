-- | オーディオグラフと音源ワークレット (Synth.Worklet) への接続
module Audio where

import Prelude

import Data.Array as A
import Data.Nullable (Nullable)
import Data.Number (round)
import Effect (Effect)
import Presets (Patch)
import Synth.Types (Msg(..))
import Synth.Types as T
import Web.Dom (Blob)

-- | 保存用の音色 (JS のオブジェクト)
foreign import data JSPatch :: Type
-- | オシロスコープ用の波形 (Float32Array)
foreign import data SampleBuf :: Type

-- | ワークレットへ送るイベント。t はサンプルフレーム (0 は即時)。WAV 書き出しでは秒
type EngineEvent = T.EngineEvent

-- | 保存データから読んだ音色 (数でないもの・無いものは NaN、am は -1 / 0 / 1)
type LooseOp =
  { ar :: Number, dr :: Number, sr :: Number, rr :: Number, sl :: Number, tl :: Number, ks :: Number, mul :: Number, dt :: Number, am :: Int, wave :: Number }

type LoosePatch =
  { name :: String, alg :: Number, fb :: Number, freq :: Number, pmd :: Number, amd :: Number, start :: Number, time :: Number
  , ops :: Array LooseOp, note :: Number, pan :: Number }

foreign import patchToJS :: Boolean -> Patch -> JSPatch
foreign import ensureImpl :: Effect (Array Patch) -> Effect Number -> Effect Unit -> (String -> Effect Unit) -> Effect Unit -> Effect Unit
foreign import postMsg :: Msg -> Effect Unit
foreign import currentTime :: Effect Number
foreign import sampleRate :: Effect Number
foreign import audioState :: Effect String
foreign import hasNode :: Effect Boolean
foreign import setMasterGain :: Number -> Effect Unit
foreign import scopeData :: Effect (Nullable SampleBuf)
foreign import bufLength :: SampleBuf -> Int
foreign import bufAt :: SampleBuf -> Int -> Number
foreign import renderWavImpl :: T.Options -> Number -> Number -> Number -> (Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
foreign import parseLooseBank :: String -> Nullable (Array (Nullable LoosePatch))
foreign import stringifyBank :: Array JSPatch -> Boolean -> String

postEvents :: Array EngineEvent -> Effect Unit
postEvents evs = unless (A.null evs) $ postMsg (Events evs)

postPatch :: Int -> Patch -> Effect Unit
postPatch i p = postMsg (SetPatch i p)

postPatches :: Array Patch -> Effect Unit
postPatches = postMsg <<< SetPatches

postStop :: Array Int -> Effect Unit
postStop = postMsg <<< Stop

postPanic :: Effect Unit
postPanic = postMsg Panic

-- | WAV 書き出しのサンプルレート
wavRate :: Number
wavRate = 44100.0

-- | 曲全体を WAV にする。events の t は秒、duration は曲の長さ (秒)、gain はマスター音量
renderWav :: Array Patch -> Array EngineEvent -> Number -> Number -> (Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
renderWav patches events = renderWavImpl { patches, events: events <#> \e -> e { t = round (e.t * wavRate) } } wavRate
