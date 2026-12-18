-- | Web Audio API への薄い接続 (FFI)
module Web.Audio where

import Prelude

import Data.ArrayBuffer.Types (Float32Array)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)

-- | AudioContext か OfflineAudioContext
foreign import data Context :: Type
foreign import data Node :: Type
foreign import data Param :: Type
foreign import data AudioBuffer :: Type

foreign import newAudioContext :: Effect Context
-- | チャンネル数・長さ (サンプル)・サンプルレート
foreign import newOfflineContext :: Int -> Int -> Number -> Effect Context
foreign import state :: Context -> Effect String
foreign import resume :: Context -> Effect Unit
foreign import onStateChange :: Context -> Effect Unit -> Effect Unit
foreign import currentTime :: Context -> Effect Number
foreign import sampleRate :: Context -> Number
foreign import destination :: Context -> Node
foreign import connect :: Node -> Node -> Effect Unit
foreign import addModuleImpl :: Context -> String -> EffectFnAff Unit
-- | 入力なし・出力 1 つ (チャンネル数を指定) の AudioWorkletNode
foreign import newWorkletNode :: forall opts. Context -> String -> Int -> opts -> Effect Node
foreign import postMessage :: forall msg. Node -> msg -> Effect Unit
foreign import newGain :: Context -> Effect Node
foreign import gainParam :: Node -> Param
foreign import newCompressor :: Context -> Effect Node
-- | DynamicsCompressorNode の threshold・knee・ratio・attack・release
foreign import compressorParam :: Node -> String -> Param
foreign import setValue :: Param -> Number -> Effect Unit
-- | 値・開始時刻・時定数
foreign import setTargetAtTime :: Param -> Number -> Number -> Number -> Effect Unit
foreign import newAnalyser :: Context -> Int -> Effect Node
foreign import getFloatTimeDomainData :: Node -> Float32Array -> Effect Unit
foreign import startRenderingImpl :: Context -> EffectFnAff AudioBuffer
foreign import numberOfChannels :: AudioBuffer -> Int
foreign import bufferLength :: AudioBuffer -> Int
foreign import bufferSampleRate :: AudioBuffer -> Number
foreign import getChannelData :: AudioBuffer -> Int -> Effect Float32Array

-- | AudioWorklet のモジュールを読み込む
addModule :: Context -> String -> Aff Unit
addModule ctx url = fromEffectFnAff (addModuleImpl ctx url)

-- | OfflineAudioContext で描く
startRendering :: Context -> Aff AudioBuffer
startRendering = fromEffectFnAff <<< startRenderingImpl

-- | 音源ワークレットのソース (Synth.Worklet を別に束ねた JS)。ビルド時に文字列として埋め込まれる
foreign import workletSource :: String
