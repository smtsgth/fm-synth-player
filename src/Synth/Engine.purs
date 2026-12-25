-- | 4 オペレータ FM 音源エンジン
-- |
-- | 音源モデル (YM2203/YM2612 系の OPN を簡略化し、拡張したもの)
-- |   - 1 ボイス = 4 オペレータ、8 種類のアルゴリズム、OP1 のセルフフィードバック
-- |   - エンベロープ: AR / DR / SL / SR / RR (dB 領域で計算)、TL、キースケール
-- |   - MUL (周波数倍率)、DT (デチューン)、LFO によるビブラート / トレモロ (AM)
-- |   - オペレータ波形: サイン / ハーフサイン / 絶対値サイン / 矩形 / ノコギリ / ノイズ
-- |   - ピッチエンベロープ (発音直後の音程が指数カーブで元に戻る。ドラムのピッチ下降用)
-- |
-- | 実装の方針
-- |   - 全ボイスの演算状態を 1 本の Float64Array に置き、サンプルごとの処理では割り当てをしない
-- |   - アルゴリズムは「どのオペレータがどれを変調するか」の係数表で表し、
-- |     サンプルごとのループに分岐を入れない
-- |   - LFO とピッチエンベロープはブロック (イベントで区切った区間) ごとに 1 回計算する
-- |   - ボイスの計算 (render) は、WebAssembly 版 (wasm/gen.mjs が生成。下の「WebAssembly との接続」) があればそちらで行う。
-- |     render と opSample を写したものなので、**ここの計算を変えたら wasm/gen.mjs も同じに直す**
-- |     (npm run test:wasm が、出力の一致を確かめる)。発音・消音・音色の反映・予約の処理は JS のまま
-- @inline Synth.Engine.isActive arity=2
-- @inline Synth.Engine.opSample arity=12
-- @inline Synth.Engine.stageAdd never
-- @inline Synth.Engine.stageMul never
-- @inline Synth.Engine.stageLim never
-- @inline Synth.Engine.nextStage never
-- @inline Synth.Engine.lfoStep never
-- @inline Synth.Engine.pegStep never
module Synth.Engine
  ( Engine
  , Wasm
  , create
  , handleMsg
  , process
  -- 以下は WebAssembly 版のソースを作る wasm/gen.mjs とテスト (tools/・bench/) も使う
  , voiceStride
  , opBase
  , opStride
  , vActive
  , vNote
  , vGain
  , vPanL
  , vPanR
  , vPatch
  , vAlg
  , vFbs
  , vFb1
  , vFb2
  , vLfoPh
  , vLfoFreq
  , vPmd
  , vAmd
  , vPegStart
  , vPegTime
  , vPegT
  , oPhase
  , oInc
  , oEnv
  , oStage
  , oArK
  , oDrD
  , oSrD
  , oRrD
  , oSlDb
  , oTlDb
  , oAm
  , oTab
  , oNoise
  , oNph
  , oNv
  , modIndex
  , expSteps
  , outScale
  , noiseRate
  , noiseScale
  , feedbackScale
  , tabSize
  , routingStride
  , modAt
  , outAt
  , expTab
  , routing
  , tables
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (for_)
import Data.Int (ceil, toNumber)
import Data.Int.Bits (shl, xor, zshr, (.&.))
import Data.Map as M
import Control.Alt ((<|>))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs, cos, exp, floor, infinity, ln10, pi, pow, sin)
import Data.Set as S
import Data.Tuple (Tuple(..))
import Effect (Effect, whileE)
import Effect.Ref (Ref)
import Effect.Uncurried (EffectFn2, EffectFn3, EffectFn4, EffectFn6, runEffectFn2, runEffectFn3, runEffectFn4, runEffectFn6)
import Data.Function.Uncurried (Fn2, mkFn2, runFn2)
import Effect.Ref as Ref
import Partial.Unsafe (unsafePartial)
import Presets (Op, Patch, algCount, algorithms, centerPan, defPitch, maxPan, middleC, opCount, waveNoise)
import Synth.Types (EngineEvent, F64, Msg(..), Options, Out, Table, Wave, addTo, at, attackCoef, dbPerSample, dtCents, envMax, keyScaleBoost, loop, newF64, numVoices, outLen, rd, releaseRate, stAttack, stDecay, stOff, stRelease, stSustain, sustainDb, table, toIdx, totalLevelDb, wave, waveAt, wr, zeroMulRatio)

-- ------------------------------------------------------------------ WebAssembly との接続
-- | WebAssembly との接続: 音源の計算 (下の render) を WebAssembly に任せるための入口 (実体は Engine.js)
-- |
-- | 【全体像】
-- | WebAssembly 版の音源 (wasm/ の AssemblyScript。このファイルの render を写したもの) は、
-- | 全ボイスの状態 (st) を自分のメモリに持つ。JS 側 (発音・消音・音色の反映) はその同じメモリを
-- | Float64Array として読み書きするので、状態を写し合う必要はない (stateOf)。
-- |
-- | 【1 ブロックの流れ】 (呼び出しは下の process が行う)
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

-- | 読み込み済みの WebAssembly の音源 (JS のオブジェクト。上の「Wasm の中身」を参照)
foreign import data Wasm :: Type

-- | 全ボイスの状態の配列 (WebAssembly のメモリの上に作った Float64Array)。下の create で st にする。
-- | 長さは numVoices × voiceStride (264 × 84)。何度呼んでも同じ配列を返す
foreign import wasmState :: Wasm -> F64

-- | 1 ブロックに描ける最大のサンプル数 (WebAssembly 側の出力バッファの長さ。4096)。
-- | これより大きいブロックは、process が WebAssembly を使わず JS で計算する
foreign import wasmCapacity :: Wasm -> Int

-- | 表とサンプルレートを WebAssembly のメモリへ写す。create が、状態の初期化の前に 1 回だけ呼ぶ。
-- | 引数は 減衰 (dB) → 振幅の表・アルゴリズムの係数の表・波形表・サンプルレート・ノイズの乱数の種。
-- | 表の定義は このファイルの 1 か所だけにして、WebAssembly 側はこれを写して使う
-- | (表の長さが WebAssembly 側の領域と合っているかは、tools/test_wasm.mjs が確かめる)。
-- | ノイズの乱数の種も、JS 版の初期値 (noiseSeed) に設定する (WAV の結果が JS だけで計算したときと一致するように)
foreign import wasmSetup :: EffectFn6 Wasm Table Table Wave Number Int Unit

-- | ブロックの始め: WebAssembly 側の出力 (先頭 n サンプル) を 0 に戻す
foreign import wasmBegin :: EffectFn2 Wasm Int Unit

-- | 区間 [s, e) を描いて、WebAssembly 側の出力に足す。鳴っているボイスすべてを、WebAssembly の中で計算する
foreign import wasmRender :: EffectFn3 Wasm Int Int Unit

-- | ブロックの終わり: WebAssembly 側の出力 (先頭 n サンプル) を、左右の出力 (outL・outR) へ足す。
-- | 「足す」のは process の約束 (出力は 0 で渡され、描いた分が足される) に合わせたもので、
-- | ステレオなら 0 に足すので、WebAssembly 側の値がそのまま (ビット単位で) 写る
foreign import wasmFinish :: EffectFn4 Wasm Out Out Int Unit

-- ------------------------------------------------------------------ 定数
-- エンベロープの段階・envMax など、音色エディタの図と共通の定数は Synth.Types にある。
-- WebAssembly 版 (wasm/gen.mjs) は、ここと Synth.Types の定数を、コンパイルした JS から読み込んで使う
-- (同じ値を 2 か所に書かない)。
-- 表そのもの (expTab・tables・routing) は、WebAssembly 版へ起動時に写すので、定義はここ 1 か所のまま (wasmSetup)。
-- 音色から各ボイスのパラメータ (位相の増分・レート・TL など) を計算する applyPatch は JS だけにある。WebAssembly 版は、
-- その結果が入った st を読んで、サンプルごとの計算だけを行う

modIndex :: Number
modIndex = 2.0 -- フルスケールのモジュレータ出力 = ±2 周期 (4π rad) の位相変調

dbToLin :: Number
dbToLin = ln10 / 20.0

-- | 減衰 (dB) → 振幅の表。1/64 dB 刻み (実機 OPN の約 0.094 dB 刻みより細かい)。exp を毎サンプル呼ぶより速い
expSteps :: Number
expSteps = 64.0

expTab :: Table
expTab = table $ A.range 0 (toIdx (envMax * expSteps) + 1) <#> \j -> exp (-(toNumber j / expSteps) * dbToLin)

-- | 減衰 att (0 ≤ att < envMax) の振幅
attToLin :: Number -> Number
attToLin att = at expTab (toIdx (att * expSteps + 0.5))

-- | ボイス全体の出力の基準レベル。複数ボイスを足しても割れにくいように 1 より小さくしてある
-- | (キャリア 1 つがフルスケールで鳴ったときの振幅)
outScale :: Number
outScale = 0.3

noiseRate :: Number
noiseRate = 4.0 -- ノイズの更新頻度 = オペレータ周波数 × この値

-- | ノイズの乱数 (xorshift32) の初期値と、[-1, 1) にするための割る数 (2^31)
noiseSeed :: Int
noiseSeed = 0x2545f491

noiseScale :: Number
noiseScale = 2147483648.0

-- | OP1 のフィードバック: 直前 2 サンプルの出力の和に、この値を掛けて平均にする
feedbackScale :: Number
feedbackScale = 0.5

-- | FB の値 → 位相変調の強さ: 2^(FB - この値) 周期 (FB7 = 2 周期、FB1 = 1/32 周期)
feedbackExponentBias :: Number
feedbackExponentBias = 6.0

-- | 音程の基準: A4 (ノート番号 69) = 440 Hz
a4Hz :: Number
a4Hz = 440.0

a4Note :: Number
a4Note = 69.0

-- | ピッチエンベロープの時定数の下限 (秒)。0 で割らないようにする
minPitchTime :: Number
minPitchTime = 0.001

-- | 音符のビブラート (MML の m): 深さ最大で ±modCents セント。音色に LFO がなければ modHz で揺らす
modCents :: Number
modCents = 50.0

modMax :: Number
modMax = 127.0

modHz :: Number
modHz = 5.0

-- | 全部のオペレータを並列に足すアルゴリズム (ボイスの初期値と、代わりの音色に使う)
parallelAlg :: Int
parallelAlg = 7

-- ------------------------------------------------------------------ 状態の配置
-- 全ボイスの状態は 1 本の Float64Array (st) に詰めてあり、番号で引く:
--   ボイス v の値      … st[v * voiceStride + 項目]
--   オペレータ k の値  … st[v * voiceStride + opBase + k * opStride + 項目] (opAt が計算する)
-- 以下の v〜 はボイス単位の項目の番号、o〜 はオペレータ単位の項目の番号
-- この配置は WebAssembly 版 (wasm/gen.mjs。rd(b + 11) などの数字) と共通。番号や大きさを変えたら、そちらも直す。
-- WebAssembly を使うときは、st は WebAssembly のメモリの上の Float64Array になる (wasmState)。
-- JS (発音・消音・音色の反映) と WebAssembly (render) が同じ配列を直接読み書きするので、状態を写し合う必要はない
vActive = 0 :: Int
vNote = 1 :: Int
vGain = 2 :: Int
vPanL = 3 :: Int
vPanR = 4 :: Int
vPatch = 5 :: Int
vAlg = 6 :: Int
vFbs = 7 :: Int -- フィードバックの強さ
vFb1 = 8 :: Int -- OP1 の直前 2 サンプルの出力
vFb2 = 9 :: Int
vLfoPh = 10 :: Int
vLfoFreq = 11 :: Int
vPmd = 12 :: Int
vAmd = 13 :: Int
vPegStart = 14 :: Int -- ピッチエンベロープの初期値 (半音)
vPegTime = 15 :: Int
vPegT = 16 :: Int -- 発音からの経過秒
vMod = 17 :: Int -- 音符のビブラートの深さ (0〜127。MML の m)

opBase = 20 :: Int -- ボイス単位の項目 (0〜19) のあとにオペレータ 4 つ分が続く
opStride = 16 :: Int
voiceStride = 84 :: Int -- opBase + 4 * opStride

oPhase = 0 :: Int -- 位相 (単位: 周期)
oInc = 1 :: Int -- 1 サンプルの位相の増分
oEnv = 2 :: Int -- 減衰量 (dB)
oStage = 3 :: Int
oArK = 4 :: Int -- アタックの係数
oDrD = 5 :: Int -- DR / SR / RR の 1 サンプルの減衰 (dB)
oSrD = 6 :: Int
oRrD = 7 :: Int
oSlDb = 8 :: Int
oTlDb = 9 :: Int
oAm = 10 :: Int -- LFO の AM を受けるか (0 / 1)
oTab = 11 :: Int -- 波形テーブルの開始位置
oNoise = 12 :: Int -- ノイズ波形か (0 / 1)
oNph = 13 :: Int -- ノイズの更新用の位相
oNv = 14 :: Int -- ノイズの現在値

-- | ボイス v のオペレータ k (0〜3) の先頭位置
opAt :: Int -> Int -> Int
opAt v k = v * voiceStride + opBase + k * opStride

-- ------------------------------------------------------------------ 波形テーブル
-- 直流成分を除き、矩形・ノコギリは倍音を制限して折り返しを抑える
tabSize :: Int
tabSize = 4096

tabLen :: Int
tabLen = tabSize + 1 -- 補間用に先頭の値を末尾にも置く

-- | 波形ごとの、直流成分を除いた後の大きさの調整。ハーフサイン / 絶対値サイン / 倍音を足して作る矩形・ノコギリ
halfSineLevel :: Number
halfSineLevel = 1.6

absSineLevel :: Number
absSineLevel = 2.2

additiveLevel :: Number
additiveLevel = 0.85

-- | 矩形とノコギリを作るときに足す倍音 (高い倍音を切って、折り返しを抑える)
squareHarmonics :: Array Int
squareHarmonics = [ 1, 3, 5, 7, 9, 11, 13, 15 ]

sawHarmonics :: Int
sawHarmonics = 16

tables :: Wave
tables = wave (A.concatMap mk waves)
  where
  mk f = A.range 0 tabSize <#> \i -> f (toNumber (i `mod` tabSize) / toNumber tabSize)
  tau = 2.0 * pi
  partials ks w x = A.foldl (\s k -> s + w k * sin (tau * toNumber k * x) / toNumber k) 0.0 ks
  waves =
    [ \x -> sin (tau * x)
    , \x -> max 0.0 (sin (tau * x)) * halfSineLevel - 1.0 / pi * halfSineLevel
    , \x -> (abs (sin (tau * x)) - 2.0 / pi) * absSineLevel
    , \x -> partials squareHarmonics (const 1.0) x * (4.0 / pi) * additiveLevel
    , \x -> partials (A.range 1 sawHarmonics) (\k -> if k .&. 1 == 1 then 1.0 else -1.0) x * (2.0 / pi) * additiveLevel
    ]

-- | 位相 p (単位: 周期) で表の start から始まる波形を線形補間して読む
-- | (呼び出し側が Fn2 を意識しなくて済むように、Fn2 版 readTabFn を包んだもの。
-- |  Fn2 にしてあるのは、PureScript の関数適用が 1 引数ずつの入れ子になるのを避け、速くするため)
readTab :: Int -> Number -> Number
readTab start p = runFn2 readTabFn start p

readTabFn :: Fn2 Int Number Number
readTabFn = mkFn2 \start p ->
  let
    x = (p - floor p) * toNumber tabSize
    i = toIdx x
    a = waveAt tables (start + i)
  in
    a + (waveAt tables (start + i + 1) - a) * (x - toNumber i)

-- ------------------------------------------------------------------ アルゴリズム
-- 1 アルゴリズムにつき 16 個の係数: OP1〜OP4 がそれぞれ OP1・OP2・OP3 から受ける変調の有無 (4 × 3) と、
-- OP1〜OP4 を出力に足すか (4)
routingStride :: Int
routingStride = opCount * (opCount - 1) + opCount

-- | 係数 1 組の中の位置: オペレータ to (0〜3) が、オペレータ from (0〜2) から受ける変調の有無
modAt :: Int -> Int -> Int
modAt to from = to * (opCount - 1) + from

-- | 係数 1 組の中の位置: オペレータ k (0〜3) を出力に足すか
outAt :: Int -> Int
outAt k = opCount * (opCount - 1) + k

-- | アルゴリズムの係数の表。Presets.algorithms の順に routingStride 個ずつ
routing :: Table
routing = table $ A.concatMap coeffs algorithms
  where
  -- 並びは modAt (受ける側ごとに、変調する側の順) のあとに outAt (出力)
  coeffs a =
    (A.range 0 (opCount - 1) >>= \to -> A.range 0 (opCount - 2) <#> \from -> flag (A.elem (Tuple from to) a.edges))
      <> (A.range 0 (opCount - 1) <#> \k -> flag (A.elem k a.carriers))
  flag on = if on then 1.0 else 0.0

-- 音色にオペレータが足りないときの代わり (OP1 だけが鳴る)
fallbackOp :: Int -> Op
fallbackOp k = { ar: 31, dr: 0, sr: 0, rr: 8, sl: 0, tl: if k == 0 then 0 else 127, ks: 0, mul: 1, dt: 0, am: false, wave: 0 }

-- | 音色の番号が見つからないときの代わりの音色 (サイン波 1 つだけ。ALG7 は 4 つを並列に足す)
fallbackPatch :: Patch
fallbackPatch =
  { name: "", alg: parallelAlg, fb: 0, lfo: { freq: 0.0, pmd: 0.0, amd: 0.0 }, pitch: defPitch
  , ops: A.range 0 (opCount - 1) <#> fallbackOp, gm: -1, note: middleC, pan: centerPan
  }

-- ------------------------------------------------------------------ エンジン
-- | エンジンの全状態。ワークレットの中に 1 つだけ作る。
-- |   st      … 全ボイス・全オペレータの演算用の値 (上の「状態の配置」を参照)
-- |   patches … 音色番号 → 音色。メインスレッドから SetPatch / SetPatches で更新される
-- |   queue   … 発音・消音の予約。時刻 (サンプルフレーム) の昇順に並んでいる
-- |   seed    … ノイズの乱数 (xorshift32) の状態。JS で計算するときだけ使う
-- |   wasm    … WebAssembly の音源 (上の「WebAssembly との接続」)。Just のあいだ、ボイスの計算 (render) をそちらに任せる。
-- |             st はその WebAssembly のメモリの上の配列なので、発音・消音・音色の反映はこれまでと同じように st へ書けばよい。
-- |             Nothing (WebAssembly が使えない環境) のときは、従来どおり全部 JS で計算する
type Engine =
  { sr :: Number
  , st :: F64
  , patches :: Ref (M.Map Int Patch)
  , queue :: Ref (Array EngineEvent) -- 時刻順の予約
  , qpos :: Ref Int -- queue のうち処理済みの数
  , seed :: Ref Int -- ノイズの乱数 (xorshift32)。WebAssembly で計算するブロックでは、WebAssembly 側の乱数 (同じ初期値・同じ式) を使う
  , wasm :: Maybe Wasm -- WebAssembly の音源 (無ければ JS で計算する)
  }

-- | エンジンを作る。sr はサンプルレート。全ボイスを無音の状態で初期化し、opts.events の予約を積む。
-- | wasm (Synth.Worklet が、読み込めたときだけ渡す) があれば:
-- |   ① 状態の配列 st を、新しく作る代わりに、その WebAssembly のメモリの上の配列にする
-- |      (メモリはゼロで始まるので、以降の初期化はどちらの場合も同じ書き込みでよい)
-- |   ② 表 (減衰 → 振幅・アルゴリズムの係数・波形) とサンプルレートを WebAssembly へ写す (wasmSetup)。
-- |      ノイズの乱数の種も、ここの seed と同じ値になる (WAV 書き出しの結果が JS だけで計算したときと一致する)
-- | ② は、全ボイスの初期化の書き込みより前に行う (WebAssembly を使える状態にしてから、状態を書く流れにそろえてある)
create :: Number -> Maybe Wasm -> Options -> Effect Engine
create sr wasm opts = do
  st <- case wasm of
    Just w -> pure (wasmState w)
    Nothing -> newF64 (numVoices * voiceStride)
  patches <- Ref.new (bankMap opts.patches)
  queue <- Ref.new []
  qpos <- Ref.new 0
  seed <- Ref.new noiseSeed
  let eng = { sr, st, patches, queue, qpos, seed, wasm }
  for_ wasm \w -> runEffectFn6 wasmSetup w expTab routing tables sr noiseSeed
  loop 0 numVoices \v -> do
    wr st (v * voiceStride + vNote) (toNumber middleC)
    wr st (v * voiceStride + vPanL) (sqrt05)
    wr st (v * voiceStride + vPanR) (sqrt05)
    wr st (v * voiceStride + vAlg) (toNumber parallelAlg)
    wr st (v * voiceStride + vPegTime) defPitch.time
    loop 0 opCount \k -> wr st (opAt v k + oEnv) envMax
  enqueue eng opts.events
  pure eng
  where
  sqrt05 = cos (pi / 4.0)

-- | 音色の配列 → 番号で引ける Map
bankMap :: Array Patch -> M.Map Int Patch
bankMap ps = M.fromFoldable (A.mapWithIndex Tuple ps)

-- | 番号の音色を返す。無ければ 0 番、それも無ければ fallbackPatch
patchOf :: Engine -> Int -> Effect Patch
patchOf eng id = do
  ps <- Ref.read eng.patches
  pure $ fromMaybe fallbackPatch (M.lookup id ps <|> M.lookup 0 ps)

-- | 音色パラメータからボイスの演算用の値を計算する (エンベロープの段階や位相は維持)
applyPatch :: Engine -> Int -> Patch -> Effect Unit
applyPatch eng v p = do
  let
    st = eng.st
    b = v * voiceStride
  wr st (b + vAlg) (toNumber (p.alg .&. (algCount - 1)))
  -- FB7 = 2 周期 (4π)、FB1 = 1/32 周期 (π/16)
  wr st (b + vFbs) (if p.fb > 0 then pow 2.0 (toNumber p.fb - feedbackExponentBias) else 0.0)
  depth <- rd st (b + vMod)
  -- ビブラートの指定があれば、音色の LFO の音程の揺れに足す
  let vibrato = depth > 0.0
  wr st (b + vLfoFreq) (if vibrato && p.lfo.freq <= 0.0 then modHz else p.lfo.freq)
  wr st (b + vPmd) (if vibrato then p.lfo.pmd + depth / modMax * modCents else p.lfo.pmd)
  wr st (b + vAmd) (if vibrato && p.lfo.freq <= 0.0 then 0.0 else p.lfo.amd)
  wr st (b + vPegStart) p.pitch.start
  wr st (b + vPegTime) (max minPitchTime (if p.pitch.time > 0.0 then p.pitch.time else defPitch.time))
  note <- rd st (b + vNote)
  let
    freq = a4Hz * pow 2.0 ((note - a4Note) / 12.0)
  loop 0 opCount \k -> do
    let
      q = fromMaybe (fallbackOp k) (A.index p.ops k)
      o = opAt v k
      ratio = if q.mul > 0 then toNumber q.mul else zeroMulRatio
      boost = keyScaleBoost note q.ks -- キースケール: 高音ほどエンベロープが速い
      rate r = if r > 0 then toNumber r + boost else 0.0
      w = if q.wave >= 0 && q.wave < waveNoise then q.wave else 0
    wr st (o + oInc) (freq * ratio * pow 2.0 (toNumber q.dt * dtCents / 1200.0) / eng.sr)
    wr st (o + oArK) (attackCoef eng.sr (rate q.ar))
    wr st (o + oDrD) (dbPerSample eng.sr (rate q.dr))
    wr st (o + oSrD) (dbPerSample eng.sr (rate q.sr))
    wr st (o + oRrD) (dbPerSample eng.sr (releaseRate q.rr + boost))
    wr st (o + oSlDb) (sustainDb q.sl)
    wr st (o + oTlDb) (totalLevelDb q.tl)
    wr st (o + oAm) (if q.am then 1.0 else 0.0)
    wr st (o + oTab) (toNumber (w * tabLen))
    wr st (o + oNoise) (if q.wave == waveNoise then 1.0 else 0.0)

-- | ボイス v が鳴っている (計算の対象) か。鳴っていないボイスは process で飛ばすので、使わないボイスは負荷にならない
isActive :: Engine -> Int -> Effect Boolean
isActive eng v = (_ /= 0.0) <$> rd eng.st (v * voiceStride + vActive)

-- | 発音。ボイス e.v に音高・音量・定位・音色を設定し、各オペレータをアタックに入れる。
-- | ボイスが無音から始まるときだけ位相・エンベロープ・フィードバックを初期化する
-- | (鳴っている途中の同じボイスへの再発音では、位相を保って波形が飛ぶクリックノイズを避ける)
noteOn :: Engine -> EngineEvent -> Effect Unit
noteOn eng e = do
  let
    st = eng.st
    v = e.v
    b = v * voiceStride
    th = toNumber (max 0 (min maxPan e.pan)) / toNumber maxPan * (pi / 2.0)
  silent <- not <$> isActive eng v
  wr st (b + vPatch) (toNumber e.patch)
  wr st (b + vNote) (toNumber e.note)
  wr st (b + vGain) e.gain
  wr st (b + vPanL) (cos th)
  wr st (b + vPanR) (sin th)
  wr st (b + vMod) (toNumber e.modDepth)
  applyPatch eng v =<< patchOf eng e.patch
  loop 0 opCount \k -> do
    let o = opAt v k
    -- 鳴っている途中の再発音では位相を保ってクリックを避ける
    when silent do
      wr st (o + oPhase) 0.0
      wr st (o + oEnv) envMax
    wr st (o + oStage) stAttack
  when silent do
    wr st (b + vFb1) 0.0
    wr st (b + vFb2) 0.0
    wr st (b + vLfoPh) 0.0
  wr st (b + vPegT) 0.0
  wr st (b + vActive) 1.0

-- | 消音。止まっていないオペレータをリリースに入れる (すぐには切らず、RR の速さで余韻を残して消える)
noteOff :: Engine -> Int -> Effect Unit
noteOff eng v = loop 0 opCount \k -> do
  let o = opAt v k
  s <- rd eng.st (o + oStage)
  when (s /= stOff) $ wr eng.st (o + oStage) stRelease

-- | ボイス番号が範囲内か (不正な番号の予約は受け付けない)
validVoice :: Int -> Boolean
validVoice v = v >= 0 && v < numVoices

-- ------------------------------------------------------------------ メッセージ
-- | メインスレッドからのメッセージを処理する (Synth.Types.Msg を参照)。
-- |   SetPatch  … 音色 1 つの更新。その音色で鳴っているボイスにも、すぐ反映する
-- |   SetPatches… 音色の総入れ替え
-- |   Events    … 発音・消音の予約を足す
-- |   Stop      … 指定ボイスの予約を捨て、鳴っていればリリースへ (曲の停止)
-- |   Panic     … 予約もボイスも全部、即座に止める
handleMsg :: Engine -> Msg -> Effect Unit
handleMsg eng = case _ of
  SetPatch id p -> do
    Ref.modify_ (M.insert id p) eng.patches
    loop 0 numVoices \v -> do
      a <- isActive eng v
      pid <- rd eng.st (v * voiceStride + vPatch)
      when (a && pid == toNumber id) $ applyPatch eng v p
  SetPatches ps -> do
    Ref.write (bankMap ps) eng.patches
    loop 0 numVoices \v -> do
      a <- isActive eng v
      when a do
        pid <- rd eng.st (v * voiceStride + vPatch)
        applyPatch eng v =<< patchOf eng (toIdx pid)
  Events evs -> enqueue eng evs
  Stop vs -> do
    let set = S.fromFoldable vs
    pending eng >>= \q -> setQueue eng (A.filter (\e -> not (S.member e.v set)) q)
    for_ (A.filter validVoice vs) (noteOff eng)
  Panic -> do
    setQueue eng []
    loop 0 numVoices \v -> do
      wr eng.st (v * voiceStride + vActive) 0.0
      loop 0 opCount \k -> do
        wr eng.st (opAt v k + oStage) stOff
        wr eng.st (opAt v k + oEnv) envMax

-- | まだ処理していない予約
pending :: Engine -> Effect (Array EngineEvent)
pending eng = A.drop <$> Ref.read eng.qpos <*> Ref.read eng.queue

-- | 予約を差し替え、処理済みの位置を 0 に戻す
setQueue :: Engine -> Array EngineEvent -> Effect Unit
setQueue eng q = do
  Ref.write q eng.queue
  Ref.write 0 eng.qpos

-- | 予約を足す。同時刻ならノートオフを先に処理する (同じボイスの次の音を消さないため)
enqueue :: Engine -> Array EngineEvent -> Effect Unit
enqueue eng evs = unless (A.null evs) do
  q <- pending eng
  setQueue eng (A.sortBy order (q <> A.filter (\e -> validVoice e.v) evs))
  where
  order a b = compare a.t b.t <> compare a.on b.on

-- | 時刻 limit までの予約を処理して、次の予約の時刻を返す (無ければ ∞)
runDue :: Engine -> Number -> Effect Number
runDue eng limit = do
  q <- Ref.read eng.queue
  let n = A.length q
  whileE (due q n) do
    i <- Ref.read eng.qpos
    Ref.write (i + 1) eng.qpos
    let e = unsafePartial (A.unsafeIndex q i)
    if e.on then noteOn eng e else noteOff eng e.v
  i <- Ref.read eng.qpos
  pure if i < n then (unsafePartial (A.unsafeIndex q i)).t else infinity
  where
  due q n = do
    i <- Ref.read eng.qpos
    pure (i < n && (unsafePartial (A.unsafeIndex q i)).t <= limit)

-- ------------------------------------------------------------------ 合成
-- | LFO 用のサイン。波形表の 0 番 (サイン波) を使う
lfoSine :: Number -> Number
lfoSine = readTab 0

-- | ノイズ波形用の乱数。xorshift32 (軽く、周期が長い) で [-1, 1) の値を返す。
-- | 毎回同じ並びになるので、WAV 書き出しも毎回同じ結果になる。
-- | WebAssembly 版 (wasm/gen.mjs の rnd) も同じ初期値・同じ式なので、同じ並びになる。
-- | ただし状態 (seed) は別々に持つ。1 ブロックが WebAssembly の上限を超えて JS で計算された場合だけ、
-- | その間は JS 側の seed が進む (通常の 128 サンプルのブロックでは起きない)
rnd :: Engine -> Effect Number
rnd eng = do
  s0 <- Ref.read eng.seed
  let
    s1 = s0 `xor` (s0 `shl` 13)
    s2 = s1 `xor` (s1 `zshr` 17)
    s3 = s2 `xor` (s2 `shl` 5)
  Ref.write s3 eng.seed
  pure (toNumber s3 / noiseScale)

-- | ボイス v のサンプル s〜e-1 を出力に足す。
-- | 4 つのオペレータを 1 つのループで OP1→OP4 の順に計算する。
-- | オペレータの状態は区間の始めに Ref へ読み、終わりに書き戻す。Ref は外へ出ないので JS の let になり、
-- | ループの中で配列に書くのは出力だけになる。
-- | WebAssembly が使えるあいだは呼ばれない (process が WebAssembly の render に任せる)。使えない環境と、
-- | 1 ブロックが WebAssembly の上限を超えたときの代わりとして残してある。
-- | 計算を変えたら、wasm/gen.mjs の render (と、SIMD 版の render2) も同じに直す
render :: Engine -> Int -> Out -> Out -> Int -> Int -> Effect Unit
render eng v outL outR s e = do
  let
    st = eng.st
    b = v * voiceStride
    dt = toNumber (e - s) / eng.sr
  -- LFO とピッチエンベロープ (区間ごとに 1 回)
  lfoFreq <- rd st (b + vLfoFreq)
  pmd <- rd st (b + vPmd)
  amd <- rd st (b + vAmd)
  let lfoOn = lfoFreq > 0.0 && (pmd > 0.0 || amd > 0.0)
  l <- lfoStep st b lfoOn lfoFreq dt
  peg <- pegStep st b dt
  let
    pm = (if lfoOn then pow 2.0 (l * pmd / 1200.0) else 1.0) * peg
    amAtt = if lfoOn then (1.0 - l) * 0.5 * amd else 0.0
  k1 <- opConsts st v 0 pm amAtt
  k2 <- opConsts st v 1 pm amAtt
  k3 <- opConsts st v 2 pm amAtt
  k4 <- opConsts st v 3 pm amAtt
  alg <- rd st (b + vAlg)
  fbs <- (_ * feedbackScale) <$> rd st (b + vFbs)
  gain <- (_ * outScale) <$> rd st (b + vGain)
  gL <- (_ * gain) <$> rd st (b + vPanL)
  gR <- (_ * gain) <$> rd st (b + vPanR)
  let r = toIdx alg * routingStride
  -- 係数はループの前に読んでおく (m21 = OP2 が OP1 から受ける変調)
  m21 <- (_ * modIndex) <$> rd routing (r + modAt 1 0)
  m31 <- (_ * modIndex) <$> rd routing (r + modAt 2 0)
  m32 <- (_ * modIndex) <$> rd routing (r + modAt 2 1)
  m41 <- (_ * modIndex) <$> rd routing (r + modAt 3 0)
  m42 <- (_ * modIndex) <$> rd routing (r + modAt 3 1)
  m43 <- (_ * modIndex) <$> rd routing (r + modAt 3 2)
  w1 <- rd routing (r + outAt 0)
  w2 <- rd routing (r + outAt 1)
  w3 <- rd routing (r + outAt 2)
  w4 <- rd routing (r + outAt 3)
  let
    o1 = opAt v 0
    o2 = opAt v 1
    o3 = opAt v 2
    o4 = opAt v 3
  -- 状態をローカル変数へ
  ph1 <- Ref.new =<< rd st (o1 + oPhase)
  en1 <- Ref.new =<< rd st (o1 + oEnv)
  sg10 <- rd st (o1 + oStage)
  sg1 <- Ref.new sg10
  np1 <- Ref.new =<< rd st (o1 + oNph)
  nv1 <- Ref.new =<< rd st (o1 + oNv)
  a1 <- Ref.new (stageAdd k1 sg10)
  u1 <- Ref.new (stageMul k1 sg10)
  l1 <- Ref.new (stageLim k1 sg10)
  ph2 <- Ref.new =<< rd st (o2 + oPhase)
  en2 <- Ref.new =<< rd st (o2 + oEnv)
  sg20 <- rd st (o2 + oStage)
  sg2 <- Ref.new sg20
  np2 <- Ref.new =<< rd st (o2 + oNph)
  nv2 <- Ref.new =<< rd st (o2 + oNv)
  a2 <- Ref.new (stageAdd k2 sg20)
  u2 <- Ref.new (stageMul k2 sg20)
  l2 <- Ref.new (stageLim k2 sg20)
  ph3 <- Ref.new =<< rd st (o3 + oPhase)
  en3 <- Ref.new =<< rd st (o3 + oEnv)
  sg30 <- rd st (o3 + oStage)
  sg3 <- Ref.new sg30
  np3 <- Ref.new =<< rd st (o3 + oNph)
  nv3 <- Ref.new =<< rd st (o3 + oNv)
  a3 <- Ref.new (stageAdd k3 sg30)
  u3 <- Ref.new (stageMul k3 sg30)
  l3 <- Ref.new (stageLim k3 sg30)
  ph4 <- Ref.new =<< rd st (o4 + oPhase)
  en4 <- Ref.new =<< rd st (o4 + oEnv)
  sg40 <- rd st (o4 + oStage)
  sg4 <- Ref.new sg40
  np4 <- Ref.new =<< rd st (o4 + oNph)
  nv4 <- Ref.new =<< rd st (o4 + oNv)
  a4 <- Ref.new (stageAdd k4 sg40)
  u4 <- Ref.new (stageMul k4 sg40)
  l4 <- Ref.new (stageLim k4 sg40)
  fb1 <- Ref.new =<< rd st (b + vFb1)
  fb2 <- Ref.new =<< rd st (b + vFb2)
  y1 <- Ref.new 0.0
  y2 <- Ref.new 0.0
  y3 <- Ref.new 0.0
  y4 <- Ref.new 0.0
  loop s e \i -> do
    f1 <- Ref.read fb1
    f2 <- Ref.read fb2
    opSample eng k1 ph1 en1 sg1 np1 nv1 a1 u1 l1 ((f1 + f2) * fbs) y1
    c1 <- Ref.read y1
    Ref.write f1 fb2
    Ref.write c1 fb1
    opSample eng k2 ph2 en2 sg2 np2 nv2 a2 u2 l2 (m21 * c1) y2
    c2 <- Ref.read y2
    opSample eng k3 ph3 en3 sg3 np3 nv3 a3 u3 l3 (m31 * c1 + m32 * c2) y3
    c3 <- Ref.read y3
    opSample eng k4 ph4 en4 sg4 np4 nv4 a4 u4 l4 (m41 * c1 + m42 * c2 + m43 * c3) y4
    c4 <- Ref.read y4
    let out = w1 * c1 + w2 * c2 + w3 * c3 + w4 * c4
    addTo outL i (out * gL)
    addTo outR i (out * gR)
  -- 状態を書き戻す
  wr st (o1 + oPhase) =<< Ref.read ph1
  wr st (o1 + oEnv) =<< Ref.read en1
  wr st (o1 + oStage) =<< Ref.read sg1
  wr st (o1 + oNph) =<< Ref.read np1
  wr st (o1 + oNv) =<< Ref.read nv1
  wr st (o2 + oPhase) =<< Ref.read ph2
  wr st (o2 + oEnv) =<< Ref.read en2
  wr st (o2 + oStage) =<< Ref.read sg2
  wr st (o2 + oNph) =<< Ref.read np2
  wr st (o2 + oNv) =<< Ref.read nv2
  wr st (o3 + oPhase) =<< Ref.read ph3
  wr st (o3 + oEnv) =<< Ref.read en3
  wr st (o3 + oStage) =<< Ref.read sg3
  wr st (o3 + oNph) =<< Ref.read np3
  wr st (o3 + oNv) =<< Ref.read nv3
  wr st (o4 + oPhase) =<< Ref.read ph4
  wr st (o4 + oEnv) =<< Ref.read en4
  wr st (o4 + oStage) =<< Ref.read sg4
  wr st (o4 + oNph) =<< Ref.read np4
  wr st (o4 + oNv) =<< Ref.read nv4
  wr st (b + vFb1) =<< Ref.read fb1
  wr st (b + vFb2) =<< Ref.read fb2
  -- 全オペレータが止まったらボイスを空ける
  s1 <- Ref.read sg1
  s2 <- Ref.read sg2
  s3 <- Ref.read sg3
  s4 <- Ref.read sg4
  when (s1 == stOff && s2 == stOff && s3 == stOff && s4 == stOff) $ wr st (b + vActive) 0.0

-- | LFO の位相を dt 秒進めて値 (-1〜1) を返す (止まっていれば 0)
lfoStep :: F64 -> Int -> Boolean -> Number -> Number -> Effect Number
lfoStep st b on freq dt =
  if on then do
    ph0 <- rd st (b + vLfoPh)
    let ph = ph0 + freq * dt
    wr st (b + vLfoPh) (ph - floor ph)
    pure (lfoSine ph)
  else pure 0.0

-- | ピッチエンベロープの今のピッチ倍率を返し、dt 秒進める
pegStep :: F64 -> Int -> Number -> Effect Number
pegStep st b dt = do
  start <- rd st (b + vPegStart)
  if start /= 0.0 then do
    t <- rd st (b + vPegT)
    tc <- rd st (b + vPegTime)
    wr st (b + vPegT) (t + dt)
    pure (pow 2.0 (start * exp (-t / tc) / 12.0))
  else pure 1.0

-- | 区間のあいだ変わらないオペレータの値 (1 サンプルごとに配列から読み直さなくて済むよう、区間の始めにまとめて読む)
-- |   inc 位相の増分 (LFO・ピッチエンベロープを掛けた後)、arK/drD/srD/rrD 各段階の変化の速さ、
-- |   slDb サステインレベル (dB)、tlDb トータルレベル (dB)、amA LFO による音量変化の大きさ (dB)、
-- |   tab 波形表の開始位置、noise ノイズ波形か
type OpK =
  { inc :: Number, arK :: Number, drD :: Number, srD :: Number, rrD :: Number, slDb :: Number, tlDb :: Number
  , amA :: Number, tab :: Int, noise :: Boolean }

-- | ボイス v のオペレータ k の OpK を状態の配列から読む。pm はピッチの倍率 (LFO・ピッチエンベロープ)、amAtt は AM の深さ (dB)
opConsts :: F64 -> Int -> Int -> Number -> Number -> Effect OpK
opConsts st v k pm amAtt = do
  let o = opAt v k
  inc <- (_ * pm) <$> rd st (o + oInc)
  arK <- rd st (o + oArK)
  drD <- rd st (o + oDrD)
  srD <- rd st (o + oSrD)
  rrD <- rd st (o + oRrD)
  slDb <- rd st (o + oSlDb)
  tlDb <- rd st (o + oTlDb)
  amA <- (_ * amAtt) <$> rd st (o + oAm)
  tab <- toIdx <$> rd st (o + oTab)
  noise <- (_ /= 0.0) <$> rd st (o + oNoise)
  pure { inc, arK, drD, srD, rrD, slDb, tlDb, amA, tab, noise }

-- | オペレータを 1 サンプル進め、変調 md を受けた出力を y に書く。
-- | 状態は位相・減衰量・段階・ノイズの位相・ノイズの値と、今の段階の係数 (add・mul・lim)。
-- | インライン展開される (Ref がローカル変数のままになるように)。
-- | wasm/gen.mjs のテンプレート op (と、SIMD 版の opV) が、これを 1 対 1 で写したもの
opSample
  :: Engine -> OpK -> Ref Number -> Ref Number -> Ref Number -> Ref Number -> Ref Number
  -> Ref Number -> Ref Number -> Ref Number -> Number -> Ref Number -> Effect Unit
opSample eng k ph en sg np nv sAdd sMul sLim md y = do
  -- エンベロープ
  g0 <- Ref.read sg
  e0 <- Ref.read en
  add <- Ref.read sAdd
  mul <- Ref.read sMul
  lim <- Ref.read sLim
  let
    x = e0 + add - (e0 + 1.0) * mul
    done = if g0 == stAttack then x <= lim else x >= lim
    e1 = if done then lim else x
    att = e1 + k.tlDb + k.amA
  Ref.write e1 en
  when done do
    let g1 = nextStage g0
    Ref.write g1 sg
    Ref.write (stageAdd k g1) sAdd
    Ref.write (stageMul k g1) sMul
    Ref.write (stageLim k g1) sLim
  -- 波形。表の読み出しは readTab と同じ計算をここに展開する
  -- (関数呼び出しのままだとループが大きすぎて JS エンジンがインライン化しないため)
  p <- Ref.read ph
  n0 <- Ref.read nv
  let
    pm = p + md
    tx = (pm - floor pm) * toNumber tabSize
    ti = toIdx tx
    ta = waveAt tables (k.tab + ti)
    wv = ta + (waveAt tables (k.tab + ti + 1) - ta) * (tx - toNumber ti)
  Ref.write
    ( if g0 == stOff || att >= envMax then 0.0
      else (if k.noise then n0 else wv) * attToLin att
    )
    y
  -- 位相を進める (ノイズはオペレータ周波数 × noiseRate で値を変える)
  let pn = p + k.inc
  Ref.write (if pn >= 1.0 then pn - 1.0 else pn) ph
  when k.noise do
    q0 <- Ref.read np
    let q = q0 + k.inc * noiseRate
    if q >= 1.0 then do
      Ref.write (q - floor q) np
      Ref.write <@> nv =<< rnd eng
    else Ref.write q np

-- エンベロープの段階ごとの係数。1 サンプルで減衰量 e を e + add - (e + 1) × mul にし、
-- アタックは lim 以下、それ以外は lim 以上になったら次の段階へ移る。
-- 段階が変わったときだけ計算し直す

stageAdd :: OpK -> Number -> Number
stageAdd k sg
  | sg == stDecay = k.drD
  | sg == stSustain = k.srD
  | sg == stRelease = k.rrD
  | otherwise = 0.0

-- | アタックは指数カーブで 0 dB へ (OPN 風の上に凸なアタック)
stageMul :: OpK -> Number -> Number
stageMul k sg = if sg == stAttack then k.arK else 0.0

-- | 次の段階へ移る境目 (アタックは 0 dB、ディケイは SL、サステイン・リリースは無音、止まっていれば無し)
stageLim :: OpK -> Number -> Number
stageLim k sg
  | sg == stAttack = 0.0
  | sg == stDecay = k.slDb
  | sg == stOff = infinity
  | otherwise = envMax

nextStage :: Number -> Number
nextStage sg
  | sg == stAttack = stDecay
  | sg == stDecay = stSustain
  | otherwise = stOff

-- | 出力バッファ (ゼロ埋め済み) に 1 ブロックを描く。frame はブロック先頭のサンプルフレーム。
-- | 予約の時刻でブロックを区切り、サンプル単位で正確に発音する。
-- |
-- | WebAssembly が使えるとき (eng.wasm が Just で、ブロックが上限 wasmCapacity に収まるとき) の流れ:
-- |   begin   … WebAssembly 側の出力 (左右、先頭 n サンプル) を 0 に戻す
-- |   render  … 予約の時刻で区切った区間 [s, e) ごとに、鳴っているボイスすべてを WebAssembly が計算する
-- |             (発音・消音の予約は区間の境目で、メッセージ (音色の更新など) はブロックの境目で、JS が処理する。状態の配列は両方が共有している)
-- |   finish  … WebAssembly 側の出力を、渡された outL / outR へ足す (足すだけなので、ここへ来る前に 0 になっていれば値はそのまま写る)
-- | 使えないとき、または 1 ブロックが上限 (4096 サンプル) を超えるときは、同じ区間を JS の render で 1 ボイスずつ計算する。
-- | 状態の配列は共有なので、ブロックごとにどちらの方法に切り替わっても、途中の状態は引き継がれる
process :: Engine -> Out -> Out -> Number -> Effect Unit
process eng outL outR frame = do
  let
    n = outLen outL
    -- WebAssembly が使えて、ブロックが WebAssembly 側の出力バッファ (最大 capacity サンプル) に収まるときだけ、WebAssembly で計算する。
    -- 以降の wasm は、このブロックで WebAssembly を使うなら Just、使わないなら Nothing
    wasm = case eng.wasm of
      Just w | n <= wasmCapacity w -> Just w
      _ -> Nothing
  -- ブロックの始め (WebAssembly のとき): WebAssembly 側の出力を 0 に戻す
  for_ wasm \w -> runEffectFn2 wasmBegin w n
  pos <- Ref.new 0
  whileE ((_ < n) <$> Ref.read pos) do
    s <- Ref.read pos
    next <- runDue eng (frame + toNumber s)
    let e = if next - frame < toNumber n then max (s + 1) (ceil (next - frame)) else n
    -- 区間 [s, e) を描く。WebAssembly なら、鳴っているボイスすべてを 1 回の呼び出しで。JS なら、鳴っているボイスを 1 つずつ
    case wasm of
      Just w -> runEffectFn3 wasmRender w s e
      Nothing ->
        loop 0 numVoices \v -> do
          a <- isActive eng v
          when a $ render eng v outL outR s e
    Ref.write e pos
  -- ブロックの終わり (WebAssembly のとき): WebAssembly 側の出力を、渡されたバッファ (左右) へ足す
  for_ wasm \w -> runEffectFn4 wasmFinish w outL outR n
