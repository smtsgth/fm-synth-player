-- | 音源とメインスレッドで共通に使うもの: やりとりする値 (メッセージの型) と、型付き配列の操作
-- |
-- | メッセージはどれも構造化複製 (postMessage) でそのまま送れる普通のオブジェクトになる。
-- | 型付き配列の操作は、音源の内側のループで割り当てを起こさないために使う。
-- |   F64   書き換えられる状態 (Float64Array)
-- |   Out   オーディオの出力バッファ (Float32Array)
-- |   Table 作ったあと変えない数表 (Float64Array)
-- | 1 要素の書き込みは範囲 [i, i + 1) の fill で行う (パッケージに 1 要素を書く関数がないため)。
-- @inline export loop arity=3
-- @inline export addTo arity=3
module Synth.Types
  ( EngineEvent
  , Msg(..)
  , Options
  , numVoices
  , F64
  , Out
  , Table
  , Wave
  , newF64
  , clearOut
  , outLen
  , table
  , wave
  , waveAt
  , rd
  , wr
  , addTo
  , at
  , toIdx
  , loop
  ) where

import Prelude

import Data.ArrayBuffer.Typed as T
import Data.ArrayBuffer.Types (Float32Array, Float64Array)
import Data.Float32 (Float32)
import Data.Int.Bits ((.|.))
import Effect (Effect, whileE)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Partial.Unsafe (unsafePartial)
import Presets (Patch)
import Unsafe.Coerce (unsafeCoerce)

-- | ボイスの数 (0〜223 メロディ、224〜247 リズムトラック、248〜263 鍵盤・ドラムパッド)
numVoices :: Int
numVoices = 264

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

-- ================================================================== 型付き配列の操作 (arraybuffer パッケージの上に作る)

type F64 = Float64Array

type Out = Float32Array

type Table = Float64Array

-- | 波形テーブル (単精度。メモリを小さく保つ)
type Wave = Float32Array

-- | 0 で埋めた n 要素の F64
newF64 :: Int -> Effect F64
newF64 = T.empty

-- | 出力バッファの長さ (サンプル数)
outLen :: Out -> Int
outLen = T.length

-- | 出力バッファを 0 で埋める (ブロックごとに、各ボイスの出力を足す前に呼ぶ)
clearOut :: Out -> Effect Unit
clearOut o = T.fill (f32 0.0) 0 (T.length o) o

-- | 数表を作る
table :: Array Number -> Table
table xs = unsafePerformEffect (T.fromArray xs)

-- | 波形テーブルを作る (単精度に丸められる)
wave :: Array Number -> Wave
wave xs = unsafePerformEffect (T.fromArray (map f32 xs))

-- | 波形テーブルの i 番目
waveAt :: Wave -> Int -> Number
waveAt t i = num (unsafePerformEffect (unsafePartial (T.unsafeAt t i)))

-- | 配列の i 番目を読む (範囲外の確認はしない。呼ぶ側が範囲内を保証する)
rd :: F64 -> Int -> Effect Number
rd a i = unsafePartial (T.unsafeAt a i)

-- | 配列の i 番目に書く
wr :: F64 -> Int -> Number -> Effect Unit
wr a i x = T.fill x i (i + 1) a

-- | 出力バッファの i 番目に x を足す (書くときに単精度へ丸められる)
addTo :: Out -> Int -> Number -> Effect Unit
addTo o i x = do
  v <- unsafePartial (T.unsafeAt o i)
  T.fill (f32 (num v + x)) i (i + 1) o

-- | 表の i 番目 (表は変わらないので純粋に読める)
at :: Table -> Int -> Number
at t i = unsafePerformEffect (unsafePartial (T.unsafeAt t i))

-- | 小数部を切り捨てて整数にする (JS の x | 0。範囲の検査をしないので速い)
toIdx :: Number -> Int
toIdx x = (unsafeCoerce x :: Int) .|. 0

-- Float32 は実行時には Number そのもの。型付き配列が書き込み時に単精度へ丸める
f32 :: Number -> Float32
f32 = unsafeCoerce

-- | Float32 の要素を Number として扱う (中身は同じ JS の数値なので型だけ変える)
num :: Float32 -> Number
num = unsafeCoerce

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
