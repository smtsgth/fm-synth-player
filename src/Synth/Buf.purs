-- | 型付き配列 (Float64Array / Float32Array) の最小限の操作
-- |
-- | 音源の内側のループで割り当てを起こさないために使う。
-- | F64 は書き換えられる状態 (読み書きは Effect)、Table は作ったあと変えない表。
-- @inline export loop arity=3
module Synth.Buf
  ( F64
  , F32
  , Table
  , newF64
  , table32
  , table64
  , rd
  , wr
  , addTo
  , at
  , len32
  , toIdx
  , loop
  ) where

import Prelude

import Data.Function.Uncurried (Fn2, runFn2)
import Effect (Effect, whileE)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn2, EffectFn3, runEffectFn2, runEffectFn3)

-- | 書き換えられる Float64Array
foreign import data F64 :: Type
-- | オーディオの出力バッファ (Float32Array)
foreign import data F32 :: Type
-- | 作ったあと変えない数表 (Float32Array か Float64Array)
foreign import data Table :: Type

foreign import newF64 :: Int -> Effect F64
foreign import f32FromArray :: Array Number -> Table
foreign import f64FromArray :: Array Number -> Table
foreign import rdImpl :: EffectFn2 F64 Int Number
foreign import wrImpl :: EffectFn3 F64 Int Number Unit
foreign import addImpl :: EffectFn3 F32 Int Number Unit
foreign import atImpl :: Fn2 Table Int Number
foreign import len32 :: F32 -> Int
-- | 小数部を切り捨てて整数にする (x | 0)
foreign import toIdx :: Number -> Int

-- | 単精度の表 (波形テーブルなど)
table32 :: Array Number -> Table
table32 = f32FromArray

-- | 倍精度の表
table64 :: Array Number -> Table
table64 = f64FromArray

rd :: F64 -> Int -> Effect Number
rd a i = runEffectFn2 rdImpl a i

wr :: F64 -> Int -> Number -> Effect Unit
wr a i x = runEffectFn3 wrImpl a i x

-- | 出力バッファの i 番目に x を足す
addTo :: F32 -> Int -> Number -> Effect Unit
addTo a i x = runEffectFn3 addImpl a i x

-- | 表の i 番目
at :: Table -> Int -> Number
at t i = runFn2 atImpl t i

-- | for (i = s; i < e; i++) f(i)。インライン展開されて割り当てのないループになる
loop :: Int -> Int -> (Int -> Effect Unit) -> Effect Unit
loop s e f = do
  r <- Ref.new s
  going <- Ref.new (s < e)
  whileE (Ref.read going) do
    i <- Ref.read r
    f i
    Ref.write (i + 1) r
    Ref.write (i + 1 < e) going
