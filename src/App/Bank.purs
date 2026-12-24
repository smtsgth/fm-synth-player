-- | 音色バンク: 定数、音色パラメータの定義、保存データ (JSON) の読み書き・検証・移行
module App.Bank where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as J
import Data.Argonaut.Parser (jsonParser)
import Data.Array as A
import Data.Either (hush)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as O
import Presets (Op, Patch, algCount, bankSize, centerPan, defLfo, defPitch, drumFirst, extFirst, maxNote, maxPan, offOp, opCount, presetBank)
import Synth.Types (dtCents, maxRate, sustainMax, sustainStepDb, totalLevelStepDb, zeroMulRatio)
import Util (clampN, fmtNum, noteName, numStr, toN, truncI)
import Web.Dom as D
import UiText as Txt

-- | 音色の名前の最大の文字数 (音色エディタの入力と、読み込みの両方)
maxNameLen :: Int
maxNameLen = 24

-- | 名前の無い音色の名前
defaultName :: String
defaultName = "Patch"

-- | 拡張音色を入れる前の形式 (メロディ 128 + ドラム 12) のドラムの数と、全体の数
oldDrumCount :: Int
oldDrumCount = 12

oldBankSize :: Int
oldBankSize = extFirst + oldDrumCount

-- | 音色バンクを localStorage に保存するときのキー (形式を変えたら版数を上げて、古い保存と混ざらないようにする)
storageKey :: String
storageKey = "fme.bank.v3"

-- | 拡張音色を入れる前の形式の保存のキー
oldStorageKey :: String
oldStorageKey = "fme.bank.v2"

-- | 編集中の曲 (MML) を localStorage に保存するときのキー
songKey :: String
songKey = "fme.song.v1"

-- | 音色番号がドラム (160 以降) か
isDrum :: Int -> Boolean
isDrum id = id >= drumFirst

type ParamDef =
  { key :: String, label :: String, min :: Number, max :: Number, step :: Number, unit :: Maybe String, tip :: String, drum :: Boolean, fmt :: Number -> String }

-- | パラメータ定義を作る (キー・ラベル・最小・最大・刻み・単位・説明)。ドラム専用でなく、表示は fmtNum (小数があれば最大 3 桁)
pdef :: String -> String -> Number -> Number -> Number -> Maybe String -> String -> ParamDef
pdef key label min max step unit tip = { key, label, min, max, step, unit, tip, drum: false, fmt: fmtNum }

-- | オペレータごとのパラメータの一覧 (音色エディタの行になる)。AR/DR/SR/RR/SL/TL/KS/MUL/DT/波形/AM。
-- | ここの範囲は、読み込んだ値を収めるときにも使う (sanitize)
opParams :: Array ParamDef
opParams =
  [ pdef "ar" "AR" 0.0 maxRate 1.0 Nothing Txt.params.arTip
  , pdef "dr" "DR" 0.0 maxRate 1.0 Nothing Txt.params.drTip
  , pdef "sl" "SL" 0.0 (toN sustainMax) 1.0 Nothing (Txt.params.slTip { db: fmtNum sustainStepDb })
  , pdef "sr" "SR" 0.0 maxRate 1.0 Nothing Txt.params.srTip
  , pdef "rr" "RR" 0.0 15.0 1.0 Nothing Txt.params.rrTip
  , pdef "tl" "TL" 0.0 127.0 1.0 Nothing (Txt.params.tlTip { db: fmtNum totalLevelStepDb })
  , pdef "ks" "KS" 0.0 3.0 1.0 Nothing Txt.params.ksTip
  , pdef "mul" "MUL" 0.0 15.0 1.0 Nothing (Txt.params.mulTip { ratio: fmtNum zeroMulRatio })
  , pdef "dt" "DT" (-7.0) 7.0 1.0 Nothing (Txt.params.dtTip { cents: fmtNum dtCents })
  ]

-- | 音色全体のパラメータ (FB・LFO・ピッチエンベロープ・ドラムの音程と定位。ALG は別の選択欄)。
-- | 範囲は、読み込んだ値を収めるときにも使う (sanitize) ので、1 つずつ名前を付けてある
fbDef :: ParamDef
fbDef = pdef "fb" "FB" 0.0 7.0 1.0 Nothing Txt.params.fbTip

lfoFreqDef :: ParamDef
lfoFreqDef = pdef "lfo.freq" Txt.params.lfoFreq 0.0 20.0 0.1 (Just "Hz") Txt.params.lfoFreqTip

lfoPmdDef :: ParamDef
lfoPmdDef = pdef "lfo.pmd" Txt.params.vibrato 0.0 100.0 1.0 (Just "cent") Txt.params.vibratoTip

lfoAmdDef :: ParamDef
lfoAmdDef = pdef "lfo.amd" Txt.params.tremolo 0.0 24.0 0.5 (Just "dB") Txt.params.tremoloTip

pitchStartDef :: ParamDef
pitchStartDef = pdef "pitch.start" Txt.params.pitchEg (-48.0) 48.0 1.0 (Just Txt.params.semitoneUnit) Txt.params.pitchEgTip

pitchTimeDef :: ParamDef
pitchTimeDef = pdef "pitch.time" Txt.params.pitchTime 0.005 1.0 0.005 (Just Txt.params.secondUnit) Txt.params.pitchTimeTip

noteDef :: ParamDef
noteDef = (pdef "note" Txt.params.note 0.0 (toN maxNote) 1.0 (Just "") Txt.params.noteTip) { drum = true, fmt = \v -> fmtNum v <> " " <> noteName (truncI v) }

panDef :: ParamDef
panDef = (pdef "pan" Txt.params.pan 0.0 (toN maxPan) 1.0 (Just "") (Txt.params.panTip { center: show centerPan })) { drum = true }

globalParams :: Array ParamDef
globalParams = [ fbDef, lfoFreqDef, lfoPmdDef, lfoAmdDef, pitchStartDef, pitchTimeDef, noteDef, panDef ]

-- | オペレータの項目 (キーで指定) を数として読む
getOp :: String -> Op -> Number
getOp k o = toN case k of
  "ar" -> o.ar
  "dr" -> o.dr
  "sl" -> o.sl
  "sr" -> o.sr
  "rr" -> o.rr
  "tl" -> o.tl
  "ks" -> o.ks
  "mul" -> o.mul
  "dt" -> o.dt
  _ -> 0

-- | オペレータの項目を書き換えた新しいオペレータを返す (元の値は変えない)
setOp :: String -> Int -> Op -> Op
setOp k v o = case k of
  "ar" -> o { ar = v }
  "dr" -> o { dr = v }
  "sl" -> o { sl = v }
  "sr" -> o { sr = v }
  "rr" -> o { rr = v }
  "tl" -> o { tl = v }
  "ks" -> o { ks = v }
  "mul" -> o { mul = v }
  "dt" -> o { dt = v }
  _ -> o

-- | 音色全体の項目を読む (id は音色番号。ドラムだけの項目はドラム以外で Nothing)
getGlobal :: String -> Int -> Patch -> Maybe Number
getGlobal k id p = case k of
  "fb" -> Just (toN p.fb)
  "lfo.freq" -> Just p.lfo.freq
  "lfo.pmd" -> Just p.lfo.pmd
  "lfo.amd" -> Just p.lfo.amd
  "pitch.start" -> Just p.pitch.start
  "pitch.time" -> Just p.pitch.time
  "note" -> if isDrum id then Just (toN p.note) else Nothing
  "pan" -> if isDrum id then Just (toN p.pan) else Nothing
  _ -> Nothing

-- | 音色全体の項目を書き換えた新しい音色を返す
setGlobal :: String -> Number -> Patch -> Patch
setGlobal k v p = case k of
  "fb" -> p { fb = truncI v }
  "lfo.freq" -> p { lfo = p.lfo { freq = v } }
  "lfo.pmd" -> p { lfo = p.lfo { pmd = v } }
  "lfo.amd" -> p { lfo = p.lfo { amd = v } }
  "pitch.start" -> p { pitch = p.pitch { start = v } }
  "pitch.time" -> p { pitch = p.pitch { time = v } }
  "note" -> p { note = truncI v }
  "pan" -> p { pan = truncI v }
  _ -> p

-- | 工場出荷時の音色。番号が範囲外なら 0 番
preset :: Int -> Patch
preset id = fromMaybe (at' 0) (A.index presetBank id)
  where
  at' i = case A.index presetBank i of
    Just p -> p
    Nothing -> preset 0

-- | 外から来た音色データを範囲内に収める (id は既定値を取るプリセットの番号)
sanitize :: Int -> LoosePatch -> Patch
sanitize id p =
  let
    base = preset id
    num v lo hi def = if N.isNaN v then def else clampN lo hi v
    -- 全体の項目は、スライダーと同じ範囲に収める
    inDef d v def = num v d.min d.max def
    nameS = if p.name /= "" then p.name else if base.name /= "" then base.name else defaultName
    opOf i =
      let
        b = fromMaybe offOp (A.index base.ops i)
        s = A.index p.ops i
        fld k lo hi def = case s of
          Just o -> num (looseOpField k o) lo hi def
          Nothing -> def
        o1 = foldl (\o d -> setOp d.key (truncI (N.round (fld d.key d.min d.max (getOp d.key b)))) o) b opParams
        am = case s of
          Just o | o.am >= 0 -> o.am == 1
          _ -> b.am
        wave = truncI (N.round (fld "wave" 0.0 (toN (A.length Txt.names.waves - 1)) (toN b.wave)))
      in
        o1 { am = am, wave = wave }
  in
    { name: SCU.take maxNameLen nameS
    , alg: truncI (num p.alg 0.0 (toN (algCount - 1)) (toN base.alg))
    , fb: truncI (inDef fbDef p.fb (toN base.fb))
    , lfo: { freq: inDef lfoFreqDef p.freq defLfo.freq, pmd: inDef lfoPmdDef p.pmd defLfo.pmd, amd: inDef lfoAmdDef p.amd defLfo.amd }
    , pitch: { start: toN (truncI (inDef pitchStartDef p.start defPitch.start)), time: inDef pitchTimeDef p.time defPitch.time }
    , ops: map opOf (A.range 0 (opCount - 1))
    , gm: base.gm
    , note: if isDrum id then truncI (N.round (inDef noteDef p.note (toN base.note))) else base.note
    , pan: if isDrum id then truncI (N.round (inDef panDef p.pan (toN base.pan))) else base.pan
    }

-- | ゆるく読んだオペレータ (JSON 由来で型が不確か) から項目を数で取り出す。無い項目は NaN
looseOpField :: String -> LooseOp -> Number
looseOpField k o = case k of
  "ar" -> o.ar
  "dr" -> o.dr
  "sl" -> o.sl
  "sr" -> o.sr
  "rr" -> o.rr
  "tl" -> o.tl
  "ks" -> o.ks
  "mul" -> o.mul
  "dt" -> o.dt
  "wave" -> o.wave
  _ -> N.nan

-- | 配列 (旧形式・メロディのみでも可) をバンクに読み込む。足りない分はプリセットで埋める
bankFrom :: Array (Maybe LoosePatch) -> Array Patch
bankFrom arr = A.mapWithIndex (\i p -> case join (A.index arr i) of
  Just lp -> sanitize i lp
  Nothing -> p) presetBank

-- | 旧形式 (0〜127 メロディ、128〜139 ドラム) を今の並びに直す
migrateOld :: forall a. Array (Maybe a) -> Array (Maybe a)
migrateOld arr = map (\i ->
  if i < extFirst then join (A.index arr i)
  else if i >= drumFirst && i < drumFirst + oldDrumCount then join (A.index arr (extFirst + i - drumFirst))
  else Nothing) (A.range 0 (bankSize - 1))

-- | 保存された文字列 → 音色の配列 (JSON として読めなかったり空なら Nothing)
readBank :: String -> Maybe (Array (Maybe LoosePatch))
readBank s = case parseBank s of
  Just arr | not (A.null arr) -> Just arr
  _ -> Nothing

-- | 起動時の音色バンクを作る。
-- | 今の形式の保存があればそれを読み、無ければ旧形式 (メロディ 128 + ドラム 12) を今の並びに直して読む。
-- | どちらも無ければ工場出荷時のまま。足りない分・壊れた値は preset と範囲内に直した値で埋める
loadBank :: Effect (Array Patch)
loadBank = do
  s <- D.lsGet storageKey
  case readBank =<< toMaybe s of
    Just arr -> pure (bankFrom arr)
    Nothing -> do
      o <- D.lsGet oldStorageKey
      pure case readBank =<< toMaybe o of
        Just arr -> bankFrom (migrateOld arr)
        Nothing -> presetBank

-- | 音色バンクを保存・書き出し用の JSON にする
jsBank :: Array Patch -> Array Json
jsBank = A.mapWithIndex (\i p -> encodePatch (isDrum i) p)

-- | 保存データから読んだオペレータ (数でないもの・無いものは NaN、am は -1 / 0 / 1)
type LooseOp =
  { ar :: Number, dr :: Number, sr :: Number, rr :: Number, sl :: Number, tl :: Number, ks :: Number, mul :: Number, dt :: Number, am :: Int, wave :: Number }

type LoosePatch =
  { name :: String, alg :: Number, fb :: Number, freq :: Number, pmd :: Number, amd :: Number, start :: Number, time :: Number
  , ops :: Array LooseOp, note :: Number, pan :: Number }

-- ================================================================== 保存形式 (JSON) の書き出し
-- | 書き出しは JSON.stringify と同じ形 (キーの並びも同じ) にする。

-- | (キー, 値) の並びからオブジェクトを作る (キーの順はそのまま)
jsonObj :: Array (Tuple String Json) -> Json
jsonObj = J.fromObject <<< O.fromFoldable

-- | 整数を JSON の数にする
jsonInt :: Int -> Json
jsonInt = J.fromNumber <<< toN

-- | 音色を保存用の JSON にする (note・pan はドラムだけ、gm は拡張音色だけ)
encodePatch :: Boolean -> Patch -> Json
encodePatch drum p = jsonObj $
  [ Tuple "name" (J.fromString p.name)
  , Tuple "alg" (jsonInt p.alg)
  , Tuple "fb" (jsonInt p.fb)
  , Tuple "lfo" (jsonObj [ Tuple "freq" (J.fromNumber p.lfo.freq), Tuple "pmd" (J.fromNumber p.lfo.pmd), Tuple "amd" (J.fromNumber p.lfo.amd) ])
  , Tuple "pitch" (jsonObj [ Tuple "start" (J.fromNumber p.pitch.start), Tuple "time" (J.fromNumber p.pitch.time) ])
  , Tuple "ops" (J.fromArray (map op p.ops))
  ]
    <> (if drum then [ Tuple "note" (jsonInt p.note), Tuple "pan" (jsonInt p.pan) ] else [])
    <> (if p.gm >= 0 then [ Tuple "gm" (jsonInt p.gm) ] else [])
  where
  op q = jsonObj
    [ Tuple "ar" (jsonInt q.ar), Tuple "dr" (jsonInt q.dr), Tuple "sl" (jsonInt q.sl), Tuple "sr" (jsonInt q.sr), Tuple "rr" (jsonInt q.rr)
    , Tuple "tl" (jsonInt q.tl), Tuple "ks" (jsonInt q.ks), Tuple "mul" (jsonInt q.mul), Tuple "dt" (jsonInt q.dt)
    , Tuple "am" (J.fromBoolean q.am), Tuple "wave" (jsonInt q.wave)
    ]

-- | 音色の配列を JSON の文字列にする (pretty なら 1 字下げで改行)
stringifyBank :: Boolean -> Array Json -> String
stringifyBank pretty ps = (if pretty then J.stringifyWithIndent 1 else J.stringify) (J.fromArray ps)

-- ================================================================== 保存形式 (JSON) の読み込み
-- | 読み込みは寛容に: 数でないもの・無いものは NaN、am は -1 (無い) / 0 / 1 にして、範囲の検査は sanitize で行う。

-- | 音色バンクの JSON を読む。null の要素は Nothing。各音色は型が不確かでも読めるようにゆるく読む
parseBank :: String -> Maybe (Array (Maybe LoosePatch))
parseBank s = do
  json <- hush (jsonParser s)
  arr <- J.toArray json
  pure (map (\p -> if J.isNull p then Nothing else Just (loosePatch p)) arr)

-- | 数として読める値 (JS の +v と同じく真偽値・数字の文字列も数とみなす)。読めなければ NaN
jsonNum :: Maybe Json -> Number
jsonNum = maybe N.nan \v ->
  J.caseJson (const N.nan)
    (\b -> if b then 1.0 else 0.0)
    (\x -> x)
    (\s -> if s == "" then N.nan else if S.trim s == "" then 0.0 else fromMaybe N.nan (N.fromString (S.trim s) >>= finiteOnly))
    (const N.nan)
    (const N.nan)
    v
  where
  finiteOnly x = if N.isFinite x then Just x else Nothing

-- | JS の真偽 (false・0・NaN・空文字・null は偽)
truthy :: Json -> Boolean
truthy = J.caseJson (const false) identity (\x -> x /= 0.0 && not (N.isNaN x)) (_ /= "") (const true) (const true)

-- | オブジェクトの項目 (オブジェクトが無ければ Nothing)
jsonField :: String -> Maybe (O.Object Json) -> Maybe Json
jsonField k o = o >>= O.lookup k

-- | JSON の音色を、欠けた項目・型の違う項目があっても読んで LoosePatch にする (後で sanitize が範囲内に直す)
loosePatch :: Json -> LoosePatch
loosePatch json =
  let
    p = J.toObject json
    lfo = jsonField "lfo" p >>= J.toObject
    pitch = jsonField "pitch" p >>= J.toObject
    ops = fromMaybe [] (jsonField "ops" p >>= J.toArray)
    opOf i =
      let
        s = A.index ops i >>= \o -> if truthy o then J.toObject o else Nothing
        f k = jsonNum (jsonField k s)
      in
        { ar: f "ar", dr: f "dr", sr: f "sr", rr: f "rr", sl: f "sl", tl: f "tl", ks: f "ks", mul: f "mul", dt: f "dt"
        , am: case jsonField "am" s of
            Nothing -> -1
            Just a | J.isNull a -> -1
            Just a -> if truthy a then 1 else 0
        , wave: f "wave"
        }
  in
    { name: maybe "" nameOf (jsonField "name" p)
    , alg: jsonNum (jsonField "alg" p)
    , fb: jsonNum (jsonField "fb" p)
    , freq: jsonNum (jsonField "freq" lfo)
    , pmd: jsonNum (jsonField "pmd" lfo)
    , amd: jsonNum (jsonField "amd" lfo)
    , start: jsonNum (jsonField "start" pitch)
    , time: jsonNum (jsonField "time" pitch)
    , ops: map opOf (A.range 0 (opCount - 1))
    , note: jsonNum (jsonField "note" p)
    , pan: jsonNum (jsonField "pan" p)
    }
  where
  -- JS の p.name ? String(p.name) : ''
  nameOf v =
    if not (truthy v) then ""
    else J.caseJson (const "") (\b -> if b then "true" else "false") numStr identity (const "") (const "[object Object]") v
