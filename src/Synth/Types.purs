-- | 音源とメインスレッドで共通に使うもの: 定数、エンベロープの式、やりとりする値 (メッセージの型) と、型付き配列の操作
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
  , melodicVoices
  , seqVoices
  , keyVoiceStart
  , numVoices
  , processorName
  , wasmBlockSize
  , envMax
  , stOff
  , stAttack
  , stDecay
  , stSustain
  , stRelease
  , dtCents
  , zeroMulRatio
  , sustainStepDb
  , sustainMax
  , totalLevelStepDb
  , maxRate
  , attackSeconds
  , dbPerSample
  , attackCoef
  , sustainDb
  , totalLevelDb
  , keyScaleBoost
  , releaseRate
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
import Data.Int (toNumber)
import Data.Int.Bits ((.|.))
import Data.Number (infinity, pow)
import Effect (Effect, whileE)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Partial.Unsafe (unsafePartial)
import Presets (Patch)
import Unsafe.Coerce (unsafeCoerce)

-- ボイスの割り当て: 曲のメロディ (0〜223)、曲のリズムトラック (224〜247)、鍵盤・ドラムパッド (248〜263) の順
melodicVoices :: Int
melodicVoices = 224

rhythmVoices :: Int
rhythmVoices = 24

keyVoices :: Int
keyVoices = 16

-- | 曲の再生に使うボイスの数
seqVoices :: Int
seqVoices = melodicVoices + rhythmVoices

-- | 鍵盤・ドラムパッド用のボイスの先頭 (曲のボイスの後ろ)
keyVoiceStart :: Int
keyVoiceStart = seqVoices

-- | ボイスの数
numVoices :: Int
numVoices = keyVoiceStart + keyVoices

-- | 音源ワークレットのプロセッサ名 (登録する側の Synth.Worklet と、ノードを作る側の Audio で同じ名前を使う)
processorName :: String
processorName = "fm-synth"

-- | WebAssembly の音源が 1 回に描けるサンプル数の上限 (出力バッファの大きさ。wasm/gen.mjs と Worklet.js も、この値を使う)
wasmBlockSize :: Int
wasmBlockSize = 4096

-- ================================================================== 音源の定数とエンベロープの式
-- 音源 (Synth.Engine) と、音色エディタのエンベロープの図 (App.PatchEditor) が同じ値と式を使う

-- | これ以上の減衰 (dB) は無音として扱う
envMax :: Number
envMax = 96.0

-- エンベロープの段階 (状態の配列には Number として置くので、段階も Number で表す)
--   stOff     : 止まっている (無音。出力は 0 で、計算も省く)
--   stAttack  : 発音直後。減衰量が 0 dB に向かって下がる (音が立ち上がる)
--   stDecay   : 最大音量から SL (サステインレベル) まで DR の速さで減衰する
--   stSustain : SL 以降。SR の速さでゆっくり減衰する (SR=0 なら保つ)
--   stRelease : 消音 (ノートオフ) 後。RR の速さで無音まで減衰する
stOff :: Number
stOff = 0.0

stAttack :: Number
stAttack = 1.0

stDecay :: Number
stDecay = 2.0

stSustain :: Number
stSustain = 3.0

stRelease :: Number
stRelease = 4.0

-- | DT 1 段あたりのデチューン量 (セント)
dtCents :: Number
dtCents = 2.5

-- | MUL が 0 のときの周波数倍率
zeroMulRatio :: Number
zeroMulRatio = 0.5

-- | SL 1 段の減衰 (dB)。SL が最大 (15) のときは sustainMaxDb まで下げる
sustainStepDb :: Number
sustainStepDb = 3.0

sustainMax :: Int
sustainMax = 15

sustainMaxDb :: Number
sustainMaxDb = 93.0

-- | TL 1 段の減衰 (dB)
totalLevelStepDb :: Number
totalLevelStepDb = 0.75

-- | レート (AR・DR・SR) の最大値。アタックはこの値で一瞬になる
maxRate :: Number
maxRate = 31.0

-- | レート 1 のときの、アタックにかかる時間の目安と、envMax 落ちるまでの時間 (秒)
slowestAttack :: Number
slowestAttack = 8.0

slowestDecay :: Number
slowestDecay = 16.0

-- | アタックの係数の曲がり具合 (大きいほど、指定した時間より早く立ち上がる)
attackCurve :: Number
attackCurve = 4.6

-- | キースケール: 基準の音 (ここより高いと速くなる) と、1 オクターブ・KS 1 段あたりに足すレート
keyScaleBaseNote :: Number
keyScaleBaseNote = 36.0

keyScaleStep :: Number
keyScaleStep = 0.5

-- | レート (0〜31、+2 で速度 2 倍) → アタックの時間 (秒)
attackSeconds :: Number -> Number
attackSeconds r
  | r <= 0.0 = infinity
  | r >= maxRate = 0.0
  | otherwise = slowestAttack * pow 2.0 (-(r - 1.0) / 2.0)

-- | レート → envMax 落ちるまでの時間 (秒)
decaySeconds :: Number -> Number
decaySeconds r
  | r <= 0.0 = infinity
  | otherwise = slowestDecay * pow 2.0 (-(min r maxRate - 1.0) / 2.0)

-- | レート r のとき 1 サンプルで減らす量 (dB)。r が 0 なら減衰しない (0 を返す)。
-- | decaySeconds 秒で envMax (96 dB) 落ちるように決める
dbPerSample :: Number -> Number -> Number
dbPerSample sr r =
  let
    t = decaySeconds r
  in
    if t == infinity then 0.0 else envMax / (t * sr)

-- | アタックの 1 サンプルあたりの係数 (減衰量 e を (e + 1) × 係数だけ減らす)
attackCoef :: Number -> Number -> Number
attackCoef sr r =
  let
    t = attackSeconds r
  in
    if t == 0.0 then 1.0 else if t == infinity then 0.0 else min 1.0 (attackCurve / (t * sr))

-- | SL の値 → サステインレベル (dB)
sustainDb :: Int -> Number
sustainDb sl = if sl >= sustainMax then sustainMaxDb else toNumber sl * sustainStepDb

-- | TL の値 → 減衰 (dB)
totalLevelDb :: Int -> Number
totalLevelDb tl = toNumber tl * totalLevelStepDb

-- | キースケールで各レートに足す値 (note は MIDI のノート番号)
keyScaleBoost :: Number -> Int -> Number
keyScaleBoost note ks = max 0.0 ((note - keyScaleBaseNote) / 12.0) * toNumber ks * keyScaleStep

-- | RR (0〜15) を、ほかのレートと同じ目盛りにする
releaseRate :: Int -> Number
releaseRate rr = toNumber (rr * 2 + 1)

-- | 発音・消音の予約。t はサンプルフレーム (0 なら届いたらすぐ)。
-- | on が false (消音) のときは v だけを見る
type EngineEvent = { t :: Number, on :: Boolean, v :: Int, note :: Int, gain :: Number, pan :: Int, patch :: Int, modDepth :: Int }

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
