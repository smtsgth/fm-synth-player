-- | 音源ワークレットの入口 (このモジュールだけを別に束ねて AudioWorklet で読み込む)
-- |
-- | ワークレットは、メインスレッドとは別のスレッドで動く音声処理の場所。ここでは Synth.Engine (音源) を 1 つ作り、
-- | メインスレッドからのメッセージ (発音の予約・音色の更新など) を受けて、ブロックごとに音を作って返す。
-- | 実際のクラスの登録 (AudioWorkletProcessor を継承する class) と WebAssembly の読み込みは、JS (Worklet.js) が行う。
module Synth.Worklet (main) where

import Prelude

import Data.ArrayBuffer.Types (Float32Array)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Uncurried (EffectFn3, mkEffectFn3)
import Presets (Patch)
import Synth.Buf (clearOut)
import Synth.Engine as E
import Synth.Types (EngineEvent, Msg)
import Synth.Wasm (Wasm)

-- | process は出力の左・右チャンネル (モノラルなら同じもの) とブロック先頭のサンプルフレームを受け取る
type Handlers = { onMessage :: Msg -> Effect Unit, process :: EffectFn3 Float32Array Float32Array Number Unit }

-- | ワークレットの初期値。音色と発音の予約、それに WebAssembly の音源
-- | (Synth/Worklet.js が読み込む。使えない環境では null で、そのときは JS の音源で計算する)。
-- | JS が作るオブジェクトなので、wasm は JS 側で「無ければ null」にそろえてある (Nullable で受ける)
type WorkletOptions = { patches :: Array Patch, events :: Array EngineEvent, wasm :: Nullable Wasm }

-- | AudioWorkletProcessor を継承したクラスを登録する (JS の class 構文が要るので FFI)。
-- | 引数はプロセッサ名と、サンプルレート・初期値から処理を作る関数
foreign import defineProcessor :: String -> (Number -> WorkletOptions -> Effect Handlers) -> Effect Unit

-- | ワークレットの登録。プロセッサ名 "fm-synth" は、メインスレッド (Audio.purs の buildGraph) がノードを作るときの名前と同じ。
-- | ノードが作られるたびに、ここの関数が呼ばれて音源が 1 つ作られる
-- | (画面の再生用の AudioContext と、WAV 書き出し用の OfflineAudioContext は、それぞれ別の音源を持つ)。
-- | process は、出力を 0 に戻してから Engine.process に渡す (Engine.process は「足す」約束のため)
main :: Effect Unit
main = defineProcessor "fm-synth" \sr opts -> do
  eng <- E.create sr (toMaybe opts.wasm) { patches: opts.patches, events: opts.events }
  pure
    { onMessage: E.handleMsg eng
    , process: mkEffectFn3 \l r frame -> do
        clearOut l
        clearOut r
        E.process eng l r frame
    }
