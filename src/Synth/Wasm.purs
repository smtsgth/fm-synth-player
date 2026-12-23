-- | 音源の計算 (Engine の render) を WebAssembly に任せるための入口
-- |
-- | WebAssembly 版の音源 (wasm/ の AssemblyScript。src/Synth/Engine.purs の render を写したもの) は、
-- | 全ボイスの状態 (Engine の st) を自分のメモリに持つ。JS 側 (発音・消音・音色の反映) はその同じメモリを
-- | Float64Array として読み書きするので、状態を写し合う必要はない。
-- | 1 ブロックの流れ: begin (出力を 0 に戻す) → render (区間ごとに何回か) → finish (ワークレットの出力へ足す)
-- |
-- | Wasm はワークレットの JS (Synth/Worklet.js) が作って渡す。使えない環境 (古いブラウザなど) では渡されず、
-- | Engine は従来どおり JS で計算する。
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

-- | 読み込み済みの WebAssembly の音源 (JS のオブジェクト)
foreign import data Wasm :: Type

-- | 全ボイスの状態の配列 (WebAssembly のメモリの上に作った Float64Array。Engine の st にする)
foreign import stateOf :: Wasm -> F64

-- | 1 ブロックに描ける最大のサンプル数
foreign import capacity :: Wasm -> Int

-- | 表 (減衰 → 振幅・アルゴリズムの係数・波形) とサンプルレート・乱数の種を WebAssembly のメモリへ写す。
-- | 引数は 減衰の表・アルゴリズムの表・波形の表・サンプルレート
foreign import setup :: EffectFn5 Wasm Table Table Wave Number Unit

-- | ブロックの始め: 出力 (先頭 n サンプル) を 0 に戻す
foreign import begin :: EffectFn2 Wasm Int Unit

-- | 区間 [s, e) を描いて、WebAssembly 側の出力に足す
foreign import render :: EffectFn3 Wasm Int Int Unit

-- | ブロックの終わり: WebAssembly 側の出力 (先頭 n サンプル) を、左右の出力へ足す
foreign import finish :: EffectFn4 Wasm Out Out Int Unit
