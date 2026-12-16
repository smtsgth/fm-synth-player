-- | 音源ワークレットの入口 (このモジュールだけを別に束ねて AudioWorklet で読み込む)
module Synth.Worklet (main) where

import Prelude

import Data.ArrayBuffer.Types (Float32Array)
import Effect (Effect)
import Effect.Uncurried (EffectFn3, mkEffectFn3)
import Synth.Buf (clearOut)
import Synth.Engine as E
import Synth.Types (Msg, Options)

-- | process は出力の左・右チャンネル (モノラルなら同じもの) とブロック先頭のサンプルフレームを受け取る
type Handlers = { onMessage :: Msg -> Effect Unit, process :: EffectFn3 Float32Array Float32Array Number Unit }

-- | AudioWorkletProcessor を継承したクラスを登録する (JS の class 構文が要るので FFI)。
-- | 引数はプロセッサ名と、サンプルレート・初期値から処理を作る関数
foreign import defineProcessor :: String -> (Number -> Options -> Effect Handlers) -> Effect Unit

main :: Effect Unit
main = defineProcessor "fm-synth" \sr opts -> do
  eng <- E.create sr opts
  pure
    { onMessage: E.handleMsg eng
    , process: mkEffectFn3 \l r frame -> do
        clearOut l
        clearOut r
        E.process eng l r frame
    }
