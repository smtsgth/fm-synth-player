-- | SoundFont (.sf2) の読み込みと再生
-- |
-- | FM 音源のかわりに、利用者が開いた SoundFont の波形で演奏する。受け取るイベントは FM 音源と同じ (ボイス番号・音程・強さ・定位・音色番号) なので、
-- | プレイヤー・鍵盤・WAV 書き出しは、そのまま使える。
-- |
-- | 音色番号の対応: @0〜@127 は GM の同じ番号、拡張音色はその音色の gm の番号、ドラムは GM のドラムキット (バンク 128) の対応する打楽器。
-- |
-- | 対応しているもの: 音域・強さごとの波形の選択、ループ、音程の補正、音量のエンベロープ、定位、ローパスフィルタ (モジュレーションのエンベロープによる開閉を含む)、
-- | 2 つの LFO (ビブラート用と、音程・音量・フィルタを揺らすモジュレーション用)、排他クラス (ハイハットなど)。
-- | 対応していないもの: エンベロープによる音程の変化、モジュレータ、24bit 波形の下位 8bit、圧縮波形 (SF3)。
module SoundFont where

import Prelude

import Data.Array as A
import Data.ArrayBuffer.Types (ArrayBuffer)
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (pow)
import Data.String.CodeUnits as SCU
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Midi (drumToGM)
import Mml as Mml
import Presets (drumFirst, extFirst, presetBank)
import Synth.Types (EngineEvent)
import Web.Dom (File)

-- ================================================================== ブラウザの機能 (実体は SoundFont.js)

foreign import data View :: Type
foreign import data Cache :: Type
foreign import data Buffer :: Type
foreign import data Voice :: Type

foreign import newView :: ArrayBuffer -> View
foreign import byteLength :: View -> Int
foreign import u8 :: View -> Int -> Int
foreign import i8 :: View -> Int -> Int
foreign import u16 :: View -> Int -> Int
foreign import i16 :: View -> Int -> Int
foreign import u32 :: View -> Int -> Int
foreign import tag :: View -> Int -> String
foreign import sampleBuffer :: View -> Int -> Int -> Number -> Effect Buffer
foreign import newCache :: Effect Cache
foreign import cached :: Cache -> Int -> Effect Buffer -> Effect Buffer
foreign import startVoice :: forall ctx node. ctx -> node -> Buffer -> VoiceParams -> Number -> Effect Voice
foreign import releaseVoice :: Voice -> Number -> Number -> Effect Unit
foreign import killVoice :: Voice -> Effect Unit
foreign import voiceStart :: Voice -> Number
foreign import voiceEnd :: Voice -> Effect Number
foreign import onEachStep :: forall ctx. ctx -> Number -> Int -> (Int -> Effect Unit) -> Effect Unit
-- | 選ばれたファイルの中身を読む
foreign import readBuffer :: File -> (ArrayBuffer -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit

-- | startVoice に渡す、鳴らし方。時間は秒、loopStart・loopEnd は波形の中の位置 (秒)
type VoiceParams =
  { speed :: Number
  , loop :: Boolean
  , loopStart :: Number
  , loopEnd :: Number
  , gain :: Number
  , pan :: Number
  , delay :: Number
  , attack :: Number
  , hold :: Number
  , decay :: Number
  , sustain :: Number
  , cutoff :: Number
  , q :: Number
  -- フィルタのエンベロープ: カットオフを最大 envCents セント動かし、そのあと envSustain セントに落ち着く
  , envCents :: Number
  , envSustain :: Number
  , envDelay :: Number
  , envAttack :: Number
  , envHold :: Number
  , envDecay :: Number
  -- ビブラート用の LFO: 始まるまでの秒、速さ (Hz)、音程の深さ (セント)
  , vibDelay :: Number
  , vibFreq :: Number
  , vibPitch :: Number
  -- モジュレーション用の LFO: 音程・フィルタはセント、音量は dB
  , lfoDelay :: Number
  , lfoFreq :: Number
  , lfoPitch :: Number
  , lfoCutoff :: Number
  , lfoVolume :: Number
  }

-- | 開いた SoundFont のブラウザへの保存 (名前とファイルの中身)。次に開いたときに loadSaved で読み戻す
foreign import storeSaved :: String -> ArrayBuffer -> Effect Unit -> (String -> Effect Unit) -> Effect Unit
foreign import loadSaved :: (String -> ArrayBuffer -> Effect Unit) -> Effect Unit
foreign import removeSaved :: Effect Unit -> (String -> Effect Unit) -> Effect Unit

-- ================================================================== 読み込んだ SoundFont

-- | 波形 1 つの見出し (shdr)。位置は smpl の先頭からのサンプル数
type Sample =
  { start :: Int, end :: Int, loopStart :: Int, loopEnd :: Int, rate :: Int, key :: Int, correction :: Int }

-- | 項目番号 (SF2 の generator) → 値
type Gens = Map.Map Int Int

-- | 音域と強さの範囲が決まった 1 つの鳴らし方 (プリセットと楽器の指定を重ねたもの)
type Region =
  { keyLo :: Int, keyHi :: Int, velLo :: Int, velHi :: Int, sample :: Int, gens :: Gens }

type Font =
  { view :: View
  , smpl :: Int -- ^ 波形データの先頭の位置 (バイト)
  , samples :: Array Sample
  , presets :: Map.Map Int (Array Region) -- ^ presetKey (バンクと番号) → 鳴らし方
  , buffers :: Cache
  }

presetKey :: Int -> Int -> Int
presetKey bank program = bank * 128 + program

-- | GM のドラムキットのバンク
drumBank :: Int
drumBank = 128

-- ---------------------------------------------------------------- generator の番号

gStartOffset :: Int
gStartOffset = 0
gEndOffset :: Int
gEndOffset = 1
gLoopStartOffset :: Int
gLoopStartOffset = 2
gLoopEndOffset :: Int
gLoopEndOffset = 3
gStartCoarse :: Int
gStartCoarse = 4
gFilterFc :: Int
gFilterFc = 8
gFilterQ :: Int
gFilterQ = 9
gModEnvToFc :: Int
gModEnvToFc = 11
gModDelay :: Int
gModDelay = 25
gModAttack :: Int
gModAttack = 26
gModHold :: Int
gModHold = 27
gModDecay :: Int
gModDecay = 28
gModSustain :: Int
gModSustain = 29
gKeyToModHold :: Int
gKeyToModHold = 31
gKeyToModDecay :: Int
gKeyToModDecay = 32
gModLfoToPitch :: Int
gModLfoToPitch = 5
gVibLfoToPitch :: Int
gVibLfoToPitch = 6
gModLfoToFc :: Int
gModLfoToFc = 10
gModLfoToVolume :: Int
gModLfoToVolume = 13
gModLfoDelay :: Int
gModLfoDelay = 21
gModLfoFreq :: Int
gModLfoFreq = 22
gVibLfoDelay :: Int
gVibLfoDelay = 23
gVibLfoFreq :: Int
gVibLfoFreq = 24
gEndCoarse :: Int
gEndCoarse = 12
gPan :: Int
gPan = 17
gDelay :: Int
gDelay = 33
gAttack :: Int
gAttack = 34
gHold :: Int
gHold = 35
gDecay :: Int
gDecay = 36
gSustain :: Int
gSustain = 37
gRelease :: Int
gRelease = 38
gKeyToHold :: Int
gKeyToHold = 39
gKeyToDecay :: Int
gKeyToDecay = 40
gInstrument :: Int
gInstrument = 41
gKeyRange :: Int
gKeyRange = 43
gVelRange :: Int
gVelRange = 44
gLoopStartCoarse :: Int
gLoopStartCoarse = 45
gAttenuation :: Int
gAttenuation = 48
gLoopEndCoarse :: Int
gLoopEndCoarse = 50
gCoarseTune :: Int
gCoarseTune = 51
gFineTune :: Int
gFineTune = 52
gSampleId :: Int
gSampleId = 53
gSampleModes :: Int
gSampleModes = 54
gScaleTuning :: Int
gScaleTuning = 56
gExclusive :: Int
gExclusive = 57
gRootKey :: Int
gRootKey = 58

-- | 指定が無いときの値 (ここに無いものは 0)
defaults :: Gens
defaults = Map.fromFoldable
  [ Tuple gFilterFc 13500, Tuple gDelay (-12000), Tuple gAttack (-12000), Tuple gHold (-12000), Tuple gDecay (-12000)
  , Tuple gRelease (-12000), Tuple gModDelay (-12000), Tuple gModAttack (-12000), Tuple gModHold (-12000), Tuple gModDecay (-12000)
  , Tuple gModLfoDelay (-12000), Tuple gVibLfoDelay (-12000)
  , Tuple gScaleTuning 100, Tuple gRootKey (-1)
  ]

-- | プリセット側の指定を、楽器側の値に足せる項目 (波形の位置や範囲などは足さない)
additive :: Array Int
additive =
  [ gFilterFc, gFilterQ, gPan, gDelay, gAttack, gHold, gDecay, gSustain, gRelease, gKeyToHold, gKeyToDecay, gAttenuation, gCoarseTune, gFineTune, gScaleTuning
  , gModEnvToFc, gModDelay, gModAttack, gModHold, gModDecay, gModSustain, gKeyToModHold, gKeyToModDecay
  , gModLfoToPitch, gVibLfoToPitch, gModLfoToFc, gModLfoToVolume, gModLfoDelay, gModLfoFreq, gVibLfoDelay, gVibLfoFreq
  ]

-- ================================================================== ファイルの解析

-- | pdta の中の 1 つの表 (位置と、項目の数)
type Table = { at :: Int, count :: Int }

-- | at からの範囲に並ぶチャンク { 名前, 中身の位置, 大きさ }
chunks :: View -> Int -> Int -> Array { id :: String, at :: Int, size :: Int }
chunks view from to = go from []
  where
  go p acc
    | p + 8 > to = acc
    | otherwise =
        let size = u32 view (p + 4)
        in if size < 0 || p + 8 + size > to then acc
           else go (p + 8 + size + size `mod` 2) (A.snoc acc { id: tag view p, at: p + 8, size })

-- | ArrayBuffer を SoundFont として読む。読めなければ Left (理由の名前: "notSf2" / "compressed" / "broken")
parse :: ArrayBuffer -> Effect (Either String Font)
parse buffer = do
  let view = newView buffer
  if byteLength view < 12 || tag view 0 /= "RIFF" || tag view 8 /= "sfbk" then pure (Left "notSf2")
  else do
    cache <- newCache
    pure (build view cache)

-- | 解析の本体: 必要な表をそろえ、波形・楽器・プリセットの順に読む。
-- |
-- | SF2 のファイルは、波形データ (sdta の smpl) と、それを組み合わせる 9 つの表 (pdta) からなる。ここで使う表のつながり:
-- |   phdr プリセット (音色。バンクと番号)  → pbag 区画 → pgen 指定 (どの楽器を使うか、値の差分)
-- |   inst 楽器                             → ibag 区画 → igen 指定 (どの波形を使うか、音域・エンベロープなど)
-- |   shdr 波形の見出し (smpl の中の位置・ループ・元の音程)
-- | phdr と inst は「自分の最初の区画の番号」だけを持ち、終わりは次の項目の最初の番号で分かる (区画と指定の関係も同じ)。
-- | 数字の 38・22・46・4 などは、規格で決まっている 1 項目のバイト数と、その中での位置。
-- |
-- | 途中で足りないものがあれば、そこで Left (理由) を返して終わる
build :: View -> Cache -> Either String Font
build view buffers = do
  let
    lists = A.filter (\c -> c.id == "LIST") (chunks view 12 (byteLength view))
    listOf name = case A.find (\c -> tag view c.at == name) lists of
      Just c -> chunks view (c.at + 4) (c.at + c.size)
      Nothing -> []
    pdta = listOf "pdta"
    -- 各表の最後の項目は終わりの目印なので、数に入れない
    table name width = case A.find (\c -> c.id == name) pdta of
      Just c | c.size >= width -> Right { at: c.at, count: c.size / width - 1 }
      _ -> Left "broken"
  smpl <- case A.find (\c -> c.id == "smpl") (listOf "sdta") of
    Just c -> Right c
    Nothing -> Left "broken"
  phdr <- table "phdr" 38
  pbag <- table "pbag" 4
  pgen <- table "pgen" 4
  inst <- table "inst" 22
  ibag <- table "ibag" 4
  igen <- table "igen" 4
  shdr <- table "shdr" 46
  -- 種類の 0x10 は圧縮した波形 (SF3)
  when (A.any (\i -> u16 view (shdr.at + i * 46 + 44) / 16 `mod` 2 == 1) (rangeTo 0 shdr.count)) (Left "compressed")
  let
    samples = times shdr.count (readSample view shdr)
    -- 楽器を先に読んでおき、プリセットから番号で引く (同じ楽器を、いくつものプリセットが使う)
    instruments = times inst.count \i ->
      let p = inst.at + i * 22
      in splitGlobal gSampleId (zones view ibag igen (u16 view (p + 20)) (u16 view (p + 42)))
    preset i =
      let
        p = phdr.at + i * 38
        ps = splitGlobal gInstrument (zones view pbag pgen (u16 view (p + 24)) (u16 view (p + 62)))
        -- プリセットの区画ごとに、指している楽器の区画をすべて重ねる
        regions = ps.locals >>= \pz -> case Map.lookup gInstrument pz >>= A.index instruments of
          Nothing -> []
          Just ins -> ins.locals # A.mapMaybe \iz ->
            -- Map.union は左が優先: 個別の指定 → 全体の指定 → 規格の既定値、の順に探すことになる
            region samples (smpl.size / 2) (Map.union pz ps.global) (Map.union iz (Map.union ins.global defaults))
      in
        Tuple (presetKey (u16 view (p + 22)) (u16 view (p + 20))) regions
    presets = Map.fromFoldable (times phdr.count preset)
  if Map.isEmpty presets then Left "broken" else Right { view, smpl: smpl.at, samples, presets, buffers }

-- | 波形の表 (shdr) の i 番目。1 項目は 46 バイトで、先頭の 20 バイト (名前) は使わない。
-- | 位置 (start など) は smpl の先頭から数えたサンプル数。key は元の音程 (MIDI の番号)、correction はそのずれ (セント)
readSample :: View -> Table -> Int -> Sample
readSample view shdr i =
  let p = shdr.at + i * 46
  in
    { start: u32 view (p + 20), end: u32 view (p + 24), loopStart: u32 view (p + 28), loopEnd: u32 view (p + 32)
    , rate: u32 view (p + 36), key: u8 view (p + 40), correction: i8 view (p + 41)
    }

-- | 区画 (bag) の番号 from〜to-1 の、それぞれの指定 (項目番号 → 値)。プリセット側と楽器側の両方に使う。
-- | bags の各項目は指定の表 gens の中の開始番号を持ち、次の項目の開始番号の手前までがその区画の指定。
-- | 壊れたファイルでも表の外を読まないように、番号は表の大きさまでに抑える
zones :: View -> Table -> Table -> Int -> Int -> Array Gens
zones view bags gens from to = times (max 0 (min to bags.count - from)) \i ->
  let
    first = u16 view (bags.at + (from + i) * 4)
    next = u16 view (bags.at + (from + i + 1) * 4)
  in
    foldl (\m j -> let p = gens.at + j * 4 in Map.insert (u16 view p) (amount (u16 view p) p) m)
      Map.empty (A.filter (_ < gens.count) (rangeTo first next))
  where
  -- 範囲と番号は符号なし、ほかは符号付き
  amount oper p =
    if oper == gKeyRange || oper == gVelRange || oper == gInstrument || oper == gSampleId then u16 view (p + 2)
    else i16 view (p + 2)

-- | 区画を、全体の指定 (ほかの区画すべてに効く) と個別の指定に分ける。
-- | link は「指す先の番号」の項目で、プリセットなら楽器の番号、楽器なら波形の番号。
-- | link を持たない最初の区画が全体の指定。2 番目以降で link を持たないものは、鳴らすものが無いので捨てる
splitGlobal :: Int -> Array Gens -> { global :: Gens, locals :: Array Gens }
splitGlobal link zs = { global, locals: A.filter (Map.member link) zs }
  where
  global = case A.head zs of
    Just z | not (Map.member link z) -> z
    _ -> Map.empty

-- | プリセット側の指定 pg と楽器側の指定 ig を重ねて、1 つの鳴らし方 (どの音域・強さで、どの波形を、どう鳴らすか) にする。
-- | 楽器側が値そのもの (ig には既定値も入っている)、プリセット側はそれに足す差分、という規格の決まりに従う。
-- | 音域や強さの範囲が重ならないときと、波形の位置が正しくないとき (total は波形全体の長さ) は Nothing
region :: Array Sample -> Int -> Gens -> Gens -> Maybe Region
region samples total pg ig = do
  sample <- Map.lookup gSampleId ig
  s <- A.index samples sample
  let
    -- 範囲は 2 つのバイト (下が最小、上が最大)。両方の指定の重なる所を使う。
    -- 指定が無いときの 0x7F00 は 0〜127 (すべての音域・強さ)、0xFF00 は 0〜255 (絞り込みなし) を表す
    range oper =
      let
        r = fromMaybe 0x7F00 (Map.lookup oper ig)
        q = fromMaybe 0xFF00 (Map.lookup oper pg)
      in
        { lo: max (r `mod` 256) (q `mod` 256), hi: min (r / 256) (q / 256) }
    keys = range gKeyRange
    vels = range gVelRange
    -- 足せる項目 (additive) だけに、プリセット側の値を足す。波形の位置や範囲などは足さない
    gens = foldl (\m oper -> maybe m (\v -> Map.insertWith (+) oper v m) (Map.lookup oper pg)) ig additive
  if keys.lo > keys.hi || vels.lo > vels.hi || s.end > total || s.start >= s.end || s.rate <= 0 then Nothing
  else Just { keyLo: keys.lo, keyHi: keys.hi, velLo: vels.lo, velHi: vels.hi, sample, gens }

rangeTo :: Int -> Int -> Array Int
rangeTo from to = if to > from then A.range from (to - 1) else []

times :: forall a. Int -> (Int -> a) -> Array a
times n f = map f (rangeTo 0 n)

-- ================================================================== 再生

-- | 全体の音量。FM 音源と聞こえる大きさが近くなるように決めた値
outputLevel :: Number
outputLevel = 0.5

-- | initialAttenuation に掛ける係数 (SoundFont を作る道具が前提にしている音源の動きに合わせる)
attenuationFactor :: Number
attenuationFactor = 0.4

-- | 同じボイスや同じ排他クラスの音を、次の音のために止めるときの時間 (秒)
cutSeconds :: Number
cutSeconds = 0.02

-- | 止める操作 (停止ボタンなど) で、最低でもかける消音の時間と、最長の時間 (秒)
minRelease :: Number
minRelease = 0.01

maxRelease :: Number
maxRelease = 20.0

type Sounding = { voice :: Voice, release :: Number }

type Player =
  { font :: Font
  -- ^ 鳴っていて、まだ離していない音 (ボイス番号ごと)
  , held :: Ref.Ref (Map.Map Int (Array Sounding))
  -- ^ 排他クラス (プリセットとの組) ごとの、最後に鳴らした音
  , exclusive :: Ref.Ref (Map.Map Int (Array Sounding))
  -- ^ 停止のために覚えておく、予約した音と鳴っている音 (ボイス番号付き)。WAV 書き出しでは使わない
  , sounding :: Ref.Ref (Array { v :: Int, s :: Sounding })
  , live :: Boolean
  }

newPlayer :: Font -> Boolean -> Effect Player
newPlayer font live = do
  held <- Ref.new Map.empty
  exclusive <- Ref.new Map.empty
  sounding <- Ref.new []
  pure { font, held, exclusive, sounding, live }

-- | 音色番号と音程 → SoundFont のプリセットと鳴らすキー
target :: Int -> Int -> { bank :: Int, program :: Int, key :: Int, drum :: Boolean }
target patch note
  | patch >= drumFirst =
      { bank: drumBank, program: 0, key: maybe note drumToGM (SCU.charAt (patch - drumFirst) Mml.drums), drum: true }
  | patch >= extFirst = { bank: 0, program: max 0 (fromMaybe 0 (map _.gm (A.index presetBank patch))), key: note, drum: false }
  | otherwise = { bank: 0, program: patch, key: note, drum: false }

-- | プリセットを探す。無ければ、同じバンクの 0 番、(メロディは) 一番番号の小さいプリセットで代える
regionsOf :: Font -> Int -> Int -> Boolean -> Array Region
regionsOf font bank program drum =
  case Map.lookup (presetKey bank program) font.presets of
    Just r -> r
    Nothing -> case Map.lookup (presetKey bank 0) font.presets of
      Just r -> r
      Nothing
        | drum -> []
        | otherwise -> fromMaybe [] (map _.value (Map.findMin font.presets))

gen :: Gens -> Int -> Int
gen g oper = fromMaybe 0 (Map.lookup oper g)

-- | タイムセント → 秒
seconds :: Int -> Number
seconds tc = pow 2.0 (Int.toNumber tc / 1200.0)

-- | 減衰 (dB) → 振幅の比
amplitude :: Number -> Number
amplitude db = pow 10.0 (-db / 20.0)

bufferOf :: Font -> Int -> Sample -> Int -> Int -> Effect Buffer
bufferOf font id s start end =
  -- 開始位置をずらす指定があるときは、別の波形として作る
  cached font.buffers (id * 100000 + start - s.start)
    (sampleBuffer font.view (font.smpl + start * 2) (end - start) (Int.toNumber (clamp 3000 384000 s.rate)))

-- | 1 つの鳴らし方を、時刻 t に始める
startRegion :: forall ctx node. Font -> ctx -> node -> EngineEvent -> Int -> Region -> Number -> Effect (Maybe Sounding)
startRegion font ctx out ev key r t = case A.index font.samples r.sample of
  Nothing -> pure Nothing
  Just s -> do
    let
      g = r.gens
      offset fine coarse = gen g fine + gen g coarse * 32768
      start = clamp s.start (s.end - 1) (s.start + offset gStartOffset gStartCoarse)
      end = clamp (start + 1) s.end (s.end + offset gEndOffset gEndCoarse)
      loopStart = s.loopStart + offset gLoopStartOffset gLoopStartCoarse
      loopEnd = s.loopEnd + offset gLoopEndOffset gLoopEndCoarse
      rate = Int.toNumber (clamp 3000 384000 s.rate)
      -- 1 と 3 はループする
      loop = gen g gSampleModes `mod` 2 == 1 && loopStart >= start && loopEnd <= end && loopEnd > loopStart
      root = if gen g gRootKey >= 0 then gen g gRootKey else if s.key <= 127 then s.key else 60
      cents = Int.toNumber ((key - root) * gen g gScaleTuning + gen g gCoarseTune * 100 + gen g gFineTune + s.correction)
      fc = clamp 1500 13500 (gen g gFilterFc)
      keyScaled oper perKey = seconds (clamp (-12000) 8000 (gen g oper + (60 - key) * gen g perKey))
      attenuation = attenuationFactor * Int.toNumber (clamp 0 1440 (gen g gAttenuation)) / 10.0
      sustainDb = Int.toNumber (clamp 0 1000 (gen g gSustain)) / 10.0
      release = clamp minRelease maxRelease (seconds (gen g gRelease))
      envCents = Int.toNumber (clamp (-12000) 12000 (gen g gModEnvToFc))
      -- モジュレーションの sustain は、最大からの下がり (0.1% 単位)。decay は全部下がりきるまでの時間
      modDrop = Int.toNumber (clamp 0 1000 (gen g gModSustain)) / 1000.0
      depth i = Int.toNumber (clamp (-12000) 12000 (gen g i))
      lfoCutoff = depth gModLfoToFc
      -- カットオフが開いたままで、動かないときは、フィルタを通さない
      filtered = fc < 13500 || envCents < 0.0 || lfoCutoff /= 0.0
      hertz c = 8.176 * pow 2.0 (Int.toNumber c / 1200.0)
      -- 音量の揺れ (指定は 0.1 dB 単位)。大きくなりすぎないように ±24 dB までにする
      tremolo = Int.toNumber (clamp (-240) 240 (gen g gModLfoToVolume)) / 10.0
    buffer <- bufferOf font r.sample s start end
    voice <- startVoice ctx out buffer
      { speed: pow 2.0 (cents / 1200.0)
      , loop
      , loopStart: Int.toNumber (loopStart - start) / rate
      , loopEnd: Int.toNumber (loopEnd - start) / rate
      , gain: max 1.0e-4 (ev.gain * outputLevel * amplitude attenuation)
      , pan: clamp (-1.0) 1.0 (Int.toNumber (gen g gPan) / 500.0 + Int.toNumber (ev.pan - 64) / 63.0)
      , delay: seconds (gen g gDelay)
      , attack: seconds (gen g gAttack)
      , hold: keyScaled gHold gKeyToHold
      -- decay は 100 dB 下がる時間なので、サステインの大きさまでの分にする
      , decay: max 0.001 (keyScaled gDecay gKeyToDecay * sustainDb / 100.0)
      , sustain: amplitude sustainDb
      , cutoff: if filtered then hertz fc else 0.0
      , q: Int.toNumber (gen g gFilterQ) / 10.0 - 3.01
      , envCents
      , envSustain: envCents * (1.0 - modDrop)
      , envDelay: seconds (gen g gModDelay)
      , envAttack: seconds (gen g gModAttack)
      , envHold: keyScaled gModHold gKeyToModHold
      , envDecay: max 0.001 (keyScaled gModDecay gKeyToModDecay * modDrop)
      , vibDelay: seconds (gen g gVibLfoDelay)
      , vibFreq: hertz (gen g gVibLfoFreq)
      -- MML の m (ビブラートの深さ) は、SoundFont の標準の割り当て (モジュレーションホイール) と同じく、最大 ±50 セントを足す
      , vibPitch: depth gVibLfoToPitch + Int.toNumber ev.modDepth / 127.0 * 50.0
      , lfoDelay: seconds (gen g gModLfoDelay)
      , lfoFreq: hertz (gen g gModLfoFreq)
      , lfoPitch: depth gModLfoToPitch
      , lfoCutoff
      , lfoVolume: tremolo
      }
      t
    pure (Just { voice, release })

-- | 音を鳴らす。now は今の時刻 (秒)、at はイベントの時刻 (秒) を返す関数 (過ぎていれば now にする)
play :: forall ctx node. Player -> ctx -> node -> Number -> (EngineEvent -> Number) -> Array EngineEvent -> Effect Unit
play player ctx out now at events = do
  -- 鳴り終わった音を忘れる
  when player.live do
    old <- Ref.read player.sounding
    kept <- A.filterA (\x -> (_ > now) <$> voiceEnd x.s.voice) old
    Ref.write kept player.sounding
  for_ events \ev -> do
    let t = max now (at ev)
    if ev.on then noteOn t ev else noteOff t ev.v
  where
  noteOn t ev = do
    let
      to = target ev.patch ev.note
      vel = clamp 1 127 (Int.round (ev.gain * 127.0))
      matched = A.filter (\r -> to.key >= r.keyLo && to.key <= r.keyHi && vel >= r.velLo && vel <= r.velHi)
        (regionsOf player.font to.bank to.program to.drum)
      classes = A.nub (A.filter (_ /= 0) (map (\r -> gen r.gens gExclusive) matched))
      classKey c = presetKey to.bank to.program * 128 + c
    -- 同じボイスで鳴っている音と、同じ排他クラスの音を止める
    noteCut t ev.v
    for_ classes \c -> do
      ex <- Ref.read player.exclusive
      for_ (fromMaybe [] (Map.lookup (classKey c) ex)) \s -> releaseVoice s.voice t cutSeconds
    started <- map A.catMaybes $ for matched \r ->
      map (map \s -> { s, loops: gen r.gens gSampleModes `mod` 2 == 1, cls: gen r.gens gExclusive }) (startRegion player.font ctx out ev to.key r t)
    -- ドラムは離す操作を無視して、波形の終わりまで鳴らす (ループする波形を除く)
    let held = map _.s (A.filter (\x -> not to.drum || x.loops) started)
    Ref.modify_ (Map.insert ev.v held) player.held
    for_ classes \c ->
      Ref.modify_ (Map.insert (classKey c) (map _.s (A.filter (\x -> x.cls == c) started))) player.exclusive
    when player.live $ Ref.modify_ (_ <> map (\x -> { v: ev.v, s: x.s }) started) player.sounding
  noteOff t v = do
    h <- Ref.read player.held
    for_ (fromMaybe [] (Map.lookup v h)) \s -> releaseVoice s.voice t s.release
    Ref.write (Map.delete v h) player.held
  noteCut t v = do
    h <- Ref.read player.held
    for_ (fromMaybe [] (Map.lookup v h)) \s -> releaseVoice s.voice t cutSeconds
    Ref.write (Map.delete v h) player.held

-- | WAV 書き出しで、予約を何秒ぶんずつ進めるか
renderStep :: Number
renderStep = 1.0

-- | 曲全体を OfflineAudioContext に描く (events の t は秒、時刻順)。最初に全部を予約すると、音の数だけノードができて遅いので、
-- | renderStep 秒ごとに止めながら、次の区間の音を足していく
render :: forall ctx node. Font -> ctx -> node -> Number -> Array EngineEvent -> Effect Unit
render font ctx out duration events = do
  player <- newPlayer font false
  let
    -- 区間 i (i 番目の renderStep 秒) の音を予約する。0 番は 1 番の分もまとめる
    part i = play player ctx out 0.0 _.t
      (A.filter (\e -> e.t < Int.toNumber (i + 2) * renderStep && (i == 0 || e.t >= Int.toNumber (i + 1) * renderStep)) events)
  part 0
  onEachStep ctx renderStep (Int.ceil (duration / renderStep)) part

-- | 指定したボイスの、予約した音を取り消し、鳴っている音を消音する (曲の停止)
stopVoices :: Player -> Number -> (Int -> Boolean) -> Effect Unit
stopVoices player now isTarget = do
  xs <- Ref.read player.sounding
  _ <- traverse stop (A.filter (\x -> isTarget x.v) xs)
  Ref.write (A.filter (\x -> not (isTarget x.v)) xs) player.sounding
  Ref.modify_ (Map.filterKeys (not <<< isTarget)) player.held
  where
  stop x =
    if voiceStart x.s.voice > now then killVoice x.s.voice
    else releaseVoice x.s.voice now x.s.release

-- | 全部の音をすぐに止める
panic :: Player -> Effect Unit
panic player = do
  xs <- Ref.read player.sounding
  for_ xs \x -> killVoice x.s.voice
  Ref.write [] player.sounding
  Ref.write Map.empty player.held
  Ref.write Map.empty player.exclusive
