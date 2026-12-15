-- | 音源ワークレットの入口 (このモジュールだけを別に束ねて AudioWorklet で読み込む)
module Synth.Worklet (main) where

import Prelude

import Effect (Effect)
import Effect.Uncurried (EffectFn3, mkEffectFn3)
import Synth.Buf (F32)
import Synth.Engine as E
import Synth.Types (Msg, Options)

type Handlers = { onMessage :: Msg -> Effect Unit, process :: EffectFn3 F32 F32 Number Unit }

-- | プロセッサ名、サンプルレートと初期値から処理を作る関数
foreign import registerImpl :: String -> (Number -> Options -> Effect Handlers) -> Effect Unit

main :: Effect Unit
main = registerImpl "fm-synth" \sr opts -> do
  eng <- E.create sr opts
  pure { onMessage: E.handleMsg eng, process: mkEffectFn3 (E.process eng) }
