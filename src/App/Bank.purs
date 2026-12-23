-- | 音色バンクの扱い: 定数、保存データの検証・移行、音色パラメータの定義
module App.Bank where

import Prelude

import BankJson as BJ
import Common (noteName)
import Data.Argonaut.Core (Json)
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Presets (Op, Patch, bankSize, drumFirst, offOp, presetBank, waveNames)
import Util (clampN, fmtNum, toN, truncI)
import Web.Dom as D

-- | 音色バンクを localStorage に保存するときのキー (形式を変えたら版数を上げて、古い保存と混ざらないようにする)
storageKey :: String
storageKey = "fme.bank.v3"

-- | 拡張音色を入れる前の形式 (メロディ 128 + ドラム 12)
oldStorageKey :: String
oldStorageKey = "fme.bank.v2"

-- | 編集中の曲 (MML) を localStorage に保存するときのキー
songKey :: String
songKey = "fme.song.v1"

-- | ボイス 0〜223 はメロディのトラック (和音を含む)、224〜247 はリズムトラック R
seqVoices :: Int
seqVoices = 248

-- | ボイス 248〜263 は鍵盤・ドラムパッド演奏用
keyVoiceStart :: Int
keyVoiceStart = 248

-- | 音色番号がドラム (160 以降) か
isDrum :: Int -> Boolean
isDrum id = id >= drumFirst

type ParamDef =
  { key :: String, label :: String, min :: Number, max :: Number, step :: Number, unit :: Maybe String, tip :: String, drum :: Boolean, fmt :: Number -> String }

-- | パラメータ定義を作る (キー・ラベル・最小・最大・刻み・単位・説明)。ドラム専用でなく、表示は fmtNum (小数があれば最大 3 桁)
pdef :: String -> String -> Number -> Number -> Number -> Maybe String -> String -> ParamDef
pdef key label min max step unit tip = { key, label, min, max, step, unit, tip, drum: false, fmt: fmtNum }

-- | オペレータごとのパラメータの一覧 (音色エディタの行になる)。AR/DR/SR/RR/SL/TL/KS/MUL/DT/波形/AM
opParams :: Array ParamDef
opParams =
  [ pdef "ar" "AR" 0.0 31.0 1.0 Nothing "アタックレート (大きいほど速い。0 で発音しない)"
  , pdef "dr" "DR" 0.0 31.0 1.0 Nothing "ディケイレート (SL まで減衰する速さ)"
  , pdef "sl" "SL" 0.0 15.0 1.0 Nothing "サスティンレベル (1 段 3 dB の減衰)"
  , pdef "sr" "SR" 0.0 31.0 1.0 Nothing "サスティンレート (SL 到達後の減衰。0 で保持)"
  , pdef "rr" "RR" 0.0 15.0 1.0 Nothing "リリースレート (キーオフ後の減衰)"
  , pdef "tl" "TL" 0.0 127.0 1.0 Nothing "トータルレベル (出力の減衰、1 段 0.75 dB)"
  , pdef "ks" "KS" 0.0 3.0 1.0 Nothing "キースケール (高音ほどエンベロープを速く)"
  , pdef "mul" "MUL" 0.0 15.0 1.0 Nothing "周波数倍率 (0 = 0.5 倍)。ノイズ波形では明るさ"
  , pdef "dt" "DT" (-7.0) 7.0 1.0 Nothing "デチューン (1 段 2.5 セント)"
  ]

-- | 音色全体のパラメータ (ALG・FB・LFO・ピッチエンベロープ・ドラムの音程と定位)
globalParams :: Array ParamDef
globalParams =
  [ pdef "fb" "FB" 0.0 7.0 1.0 Nothing "OP1 のセルフフィードバック量"
  , pdef "lfo.freq" "LFO 速度" 0.0 20.0 0.1 (Just "Hz") "LFO の周波数"
  , pdef "lfo.pmd" "ビブラート" 0.0 100.0 1.0 (Just "cent") "LFO による音程の揺れ幅"
  , pdef "lfo.amd" "トレモロ" 0.0 24.0 0.5 (Just "dB") "LFO による音量の揺れ幅 (AM をオンにした OP に掛かる)"
  , pdef "pitch.start" "ピッチEG" (-48.0) 48.0 1.0 (Just "半音") "発音直後の音程のずれ (ドラムのピッチ下降など)"
  , pdef "pitch.time" "EG 時間" 0.005 1.0 0.005 (Just "秒") "ピッチのずれが約 1/3 に戻るまでの時間"
  , (pdef "note" "発音ノート" 0.0 127.0 1.0 (Just "") "リズムトラックで鳴らすときの音程") { drum = true, fmt = \v -> fmtNum v <> " " <> noteName (truncI v) }
  , (pdef "pan" "パン" 0.0 127.0 1.0 (Just "") "リズムトラックで鳴らすときの定位 (64 が中央)") { drum = true }
  ]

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
sanitize :: Int -> BJ.LoosePatch -> Patch
sanitize id p =
  let
    base = preset id
    num v lo hi def = if N.isNaN v then def else clampN lo hi v
    nameS = if p.name /= "" then p.name else if base.name /= "" then base.name else "Patch"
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
        wave = truncI (N.round (fld "wave" 0.0 (toN (A.length waveNames - 1)) (toN b.wave)))
      in
        o1 { am = am, wave = wave }
  in
    { name: SCU.take 24 nameS
    , alg: truncI (num p.alg 0.0 7.0 (toN base.alg))
    , fb: truncI (num p.fb 0.0 7.0 (toN base.fb))
    , lfo: { freq: num p.freq 0.0 20.0 5.0, pmd: num p.pmd 0.0 100.0 0.0, amd: num p.amd 0.0 24.0 0.0 }
    , pitch: { start: toN (truncI (num p.start (-48.0) 48.0 0.0)), time: num p.time 0.005 1.0 0.05 }
    , ops: map opOf (A.range 0 3)
    , gm: base.gm
    , note: if isDrum id then truncI (N.round (num p.note 0.0 127.0 (toN base.note))) else base.note
    , pan: if isDrum id then truncI (N.round (num p.pan 0.0 127.0 (toN base.pan))) else base.pan
    }

-- | ゆるく読んだオペレータ (JSON 由来で型が不確か) から項目を数で取り出す。無い項目は NaN
looseOpField :: String -> BJ.LooseOp -> Number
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
bankFrom :: Array (Maybe BJ.LoosePatch) -> Array Patch
bankFrom arr = A.mapWithIndex (\i p -> case join (A.index arr i) of
  Just lp -> sanitize i lp
  Nothing -> p) presetBank

-- | 旧形式 (0〜127 メロディ、128〜139 ドラム) を今の並びに直す
migrateOld :: forall a. Array (Maybe a) -> Array (Maybe a)
migrateOld arr = map (\i ->
  if i < 128 then join (A.index arr i)
  else if i >= drumFirst && i < drumFirst + 12 then join (A.index arr (128 + i - drumFirst))
  else Nothing) (A.range 0 (bankSize - 1))

-- | 保存された文字列 → 音色の配列 (JSON として読めなかったり空なら Nothing)
readBank :: String -> Maybe (Array (Maybe BJ.LoosePatch))
readBank s = case BJ.parseBank s of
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
jsBank = A.mapWithIndex (\i p -> BJ.encodePatch (isDrum i) p)
