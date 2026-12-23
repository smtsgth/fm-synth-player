-- | 音源の計算 (Engine の render) を WebAssembly に任せるための入口
-- |
-- | 【全体像】
-- | WebAssembly 版の音源 (wasm/ の AssemblyScript。src/Synth/Engine.purs の render を写したもの) は、
-- | 全ボイスの状態 (Engine の st) を自分のメモリに持つ。JS 側 (発音・消音・音色の反映) はその同じメモリを
-- | Float64Array として読み書きするので、状態を写し合う必要はない (stateOf)。
-- |
-- | 【1 ブロックの流れ】 (呼び出しは Synth.Engine.process が行う)
-- |   begin   … WebAssembly 側の出力 (左右) を 0 に戻す
-- |   render  … 区間 [s, e) を描く。発音・消音の予約の時刻で区切るので、1 ブロックに何回も呼ばれる
-- |   finish  … WebAssembly 側の出力を、ワークレットの出力 (左右) へ足す
-- | create のときに 1 回だけ、setup で表と乱数の種を写す。
-- |
-- | 【Wasm の中身】
-- | Wasm は JS のオブジェクトで、Synth/Worklet.js の loadWasm が作る (中身はそちらの先頭の説明を参照):
-- |   x … WebAssembly の exports   st … 状態の配列 (Float64Array)   L / R … 出力 (Float32Array)
-- |   cap … 出力の最大サンプル数   render … 区間を描く関数 (SIMD 版か、SIMD なし版)   kind … 種類 (画面に出す名前)
-- | 使えない環境 (WebAssembly がない・SIMD 版もそれ以外も読み込めない) では Wasm は作られず、Engine は従来どおり JS で計算する。
-- |
-- | 【前提】
-- | WebAssembly のメモリは作ったときの大きさ (1 MiB) から増えない (音源が確保しない・拡張しない)。そのため、
-- | メモリの上に 1 度作った配列 (st・L・R) は、ずっと有効なまま使える。
module Synth.Wasm
  ( Wasm
  , stateOf
  , capacity
  , setup
  , begin
  , render
  , finish
  ) where

import Prelude

import Effect.Uncurried (EffectFn2, EffectFn3, EffectFn5, EffectFn4)
import Synth.Buf (F64, Out, Table, Wave)

-- | 読み込み済みの WebAssembly の音源 (JS のオブジェクト。上の「Wasm の中身」を参照)
foreign import data Wasm :: Type

-- | 全ボイスの状態の配列 (WebAssembly のメモリの上に作った Float64Array)。Engine の st にする。
-- | 長さは numVoices × voiceStride (264 × 84)。何度呼んでも同じ配列を返す
foreign import stateOf :: Wasm -> F64

-- | 1 ブロックに描ける最大のサンプル数 (WebAssembly 側の出力バッファの長さ。4096)。
-- | これより大きいブロックは、Engine が WebAssembly を使わず JS で計算する
foreign import capacity :: Wasm -> Int

-- | 表とサンプルレートを WebAssembly のメモリへ写す。Engine.create が、状態の初期化の前に 1 回だけ呼ぶ。
-- | 引数は 減衰 (dB) → 振幅の表・アルゴリズムの係数の表・波形表・サンプルレート。
-- | 表の定義は Engine.purs の 1 か所だけにして、WebAssembly 側はこれを写して使う
-- | (表の長さが WebAssembly 側の領域と合っているかは、tools/test_wasm.mjs が確かめる)。
-- | ノイズの乱数の種も、JS 版の初期値 (0x2545f491) に設定する (WAV の結果が JS だけで計算したときと一致するように)
foreign import setup :: EffectFn5 Wasm Table Table Wave Number Unit

-- | ブロックの始め: WebAssembly 側の出力 (先頭 n サンプル) を 0 に戻す
foreign import begin :: EffectFn2 Wasm Int Unit

-- | 区間 [s, e) を描いて、WebAssembly 側の出力に足す。鳴っているボイスすべてを、WebAssembly の中で計算する
foreign import render :: EffectFn3 Wasm Int Int Unit

-- | ブロックの終わり: WebAssembly 側の出力 (先頭 n サンプル) を、左右の出力 (outL・outR) へ足す。
-- | 「足す」のは Engine の process の約束 (出力は 0 で渡され、描いた分が足される) に合わせたもので、
-- | ステレオなら 0 に足すので、WebAssembly 側の値がそのまま (ビット単位で) 写る
foreign import finish :: EffectFn4 Wasm Out Out Int Unit
