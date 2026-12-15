-- | アプリ本体: 画面、MML シーケンサ、音色エディタ、鍵盤・ドラムパッド、保存
module App (init) where

import Prelude

import Audio as Au
import Common (AppApi, drumJa, kbdColor, noteName, trackColor)
import Control.Monad.ST (for) as ST
import Control.Monad.ST.Ref as STRef
import Data.Either (Either(..))
import Data.Array as A
import Data.Array.ST as STA
import Data.Foldable (foldl, for_, maximum, minimum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (replace, test) as Re
import Data.String.Regex.Flags (global, ignoreCase, noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Data.Tuple (Tuple(..))
import Effect (Effect, foreachE, forE)
import Effect.Ref as Ref
import Icons as Icons
import Midi as Midi
import Mml as Mml
import Presets (Op, Patch, offOp, bankSize, drumFirst, drumKeys, patchFamilies, presetBank, waveNames)
import Score.Model as SM
import Songs (sampleSongs)
import Util (at, clampI, clampN, fmtNum, fromCharCodes, jsonStringify, numStr, toFixed, toN, truncI)
import Web.Canvas as C
import Web.Dom as D

storageKey :: String
storageKey = "fme.bank.v3"

-- | 拡張音色を入れる前の形式 (メロディ 128 + ドラム 12)
oldStorageKey :: String
oldStorageKey = "fme.bank.v2"

songKey :: String
songKey = "fme.song.v1"

-- | ボイス 0〜111 はメロディのトラック (和音を含む)、112〜135 はリズムトラック R
seqVoices :: Int
seqVoices = 136

-- | ボイス 136〜151 は鍵盤・ドラムパッド演奏用
keyVoiceStart :: Int
keyVoiceStart = 136

numVoices :: Int
numVoices = 152

isDrum :: Int -> Boolean
isDrum id = id >= drumFirst

-- ------------------------------------------------------------------ 音色データ
type ParamDef =
  { key :: String, label :: String, min :: Number, max :: Number, step :: Number, unit :: Maybe String, tip :: String, drum :: Boolean, fmt :: Number -> String }

pdef :: String -> String -> Number -> Number -> Number -> Maybe String -> String -> ParamDef
pdef key label min max step unit tip = { key, label, min, max, step, unit, tip, drum: false, fmt: fmtNum }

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

preset :: Int -> Patch
preset id = fromMaybe (at' 0) (A.index presetBank id)
  where
  at' i = case A.index presetBank i of
    Just p -> p
    Nothing -> preset 0

-- | 外から来た音色データを範囲内に収める (id は既定値を取るプリセットの番号)
sanitize :: Int -> Au.LoosePatch -> Patch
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

looseOpField :: String -> Au.LooseOp -> Number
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
bankFrom :: Array (Maybe Au.LoosePatch) -> Array Patch
bankFrom arr = A.mapWithIndex (\i p -> case join (A.index arr i) of
  Just lp -> sanitize i lp
  Nothing -> p) presetBank

-- | 旧形式 (0〜127 メロディ、128〜139 ドラム) を今の並びに直す
migrateOld :: forall a. Array (Maybe a) -> Array (Maybe a)
migrateOld arr = map (\i ->
  if i < 128 then join (A.index arr i)
  else if i >= drumFirst && i < drumFirst + 12 then join (A.index arr (128 + i - drumFirst))
  else Nothing) (A.range 0 (bankSize - 1))

readBank :: String -> Maybe (Array (Maybe Au.LoosePatch))
readBank s = case toMaybe (Au.parseLooseBank s) of
  Just arr | not (A.null arr) -> Just (map toMaybe arr)
  _ -> Nothing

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

jsBank :: Array Patch -> Array Au.JSPatch
jsBank = A.mapWithIndex (\i p -> Au.patchToJS (isDrum i) p)

-- ------------------------------------------------------------------ 状態
type TrackView =
  { name :: String
  , color :: String
  , rhythm :: Boolean
  , elPatch :: D.Element
  , elIcon :: D.Element
  , elNote :: D.Element
  , elMeter :: D.Element
  , st :: Ref.Ref TrackState
  }

type TrackState =
  { label :: Maybe String, midi :: Maybe Int, notes :: Map.Map Int Int, level :: Number, patch :: Maybe Int, iconKey :: String, ptext :: String }

emptyTrackState :: TrackState
emptyTrackState = { label: Nothing, midi: Nothing, notes: Map.empty, level: 0.0, patch: Nothing, iconKey: "", ptext: "" }

data HeldKey = KNote Int | KPad Int | KPreview Int

derive instance Eq HeldKey
derive instance Ord HeldKey

type Env =
  { bank :: Ref.Ref (Array Patch)
  , curPatch :: Ref.Ref Int
  , clipboard :: Ref.Ref (Maybe Patch)
  , saveTimer :: Ref.Ref Int
  -- プレイヤー
  , song :: Ref.Ref (Maybe Mml.Song)
  , playing :: Ref.Ref Boolean
  , startTime :: Ref.Ref Number
  , cursor :: Ref.Ref Int
  , loopOffset :: Ref.Ref Number
  , timer :: Ref.Ref Int
  , uiQueue :: Ref.Ref (Array { time :: Number, ev :: Mml.Event })
  , tracks :: Ref.Ref (Array TrackView)
  -- 音色エディタ
  , updaters :: Ref.Ref (Array (Effect Unit))
  -- 鍵盤
  , held :: Ref.Ref (Map.Map HeldKey Int)
  , voiceLastUse :: Ref.Ref (Map.Map Int Int)
  , useCounter :: Ref.Ref Int
  , kbdOctave :: Ref.Ref Int
  , keyEls :: Ref.Ref (Array (Tuple Int D.Element))
  , pcHeld :: Ref.Ref (Map.Map String Int)
  , lastKeyState :: Ref.Ref (Map.Map Int String)
  , previewSeq :: Ref.Ref Int
  -- 曲
  , songDirty :: Ref.Ref Boolean
  , saveSongTimer :: Ref.Ref Int
  , lastSel :: Ref.Ref String
  , songLoaded :: Ref.Ref (Array (Effect Unit))
  }

newEnv :: Effect Env
newEnv = do
  b <- loadBank
  bank <- Ref.new b
  curPatch <- Ref.new 0
  clipboard <- Ref.new Nothing
  saveTimer <- Ref.new 0
  song <- Ref.new Nothing
  playing <- Ref.new false
  startTime <- Ref.new 0.0
  cursor <- Ref.new 0
  loopOffset <- Ref.new 0.0
  timer <- Ref.new 0
  uiQueue <- Ref.new []
  tracks <- Ref.new []
  updaters <- Ref.new []
  held <- Ref.new Map.empty
  voiceLastUse <- Ref.new Map.empty
  useCounter <- Ref.new 0
  kbdOctave <- Ref.new 3
  keyEls <- Ref.new []
  pcHeld <- Ref.new Map.empty
  lastKeyState <- Ref.new Map.empty
  previewSeq <- Ref.new 0
  songDirty <- Ref.new false
  saveSongTimer <- Ref.new 0
  lastSel <- Ref.new "0"
  songLoaded <- Ref.new []
  pure
    { bank, curPatch, clipboard, saveTimer, song, playing, startTime, cursor, loopOffset, timer, uiQueue, tracks, updaters
    , held, voiceLastUse, useCounter, kbdOctave, keyEls, pcHeld, lastKeyState, previewSeq, songDirty, saveSongTimer, lastSel, songLoaded
    }

getPatch :: Env -> Int -> Effect (Maybe Patch)
getPatch env i = A.index <$> Ref.read env.bank <@> i

curPatchOf :: Env -> Effect Patch
curPatchOf env = do
  i <- Ref.read env.curPatch
  fromMaybe (preset i) <$> getPatch env i

modifyCur :: Env -> (Patch -> Patch) -> Effect Unit
modifyCur env f = do
  i <- Ref.read env.curPatch
  Ref.modify_ (\b -> fromMaybe b (A.modifyAt i f b)) env.bank

saveBank :: Env -> Effect Unit
saveBank env = do
  D.clearTimeout =<< Ref.read env.saveTimer
  t <- D.setTimeout 300 do
    b <- Ref.read env.bank
    void $ D.lsSet storageKey (Au.stringifyBank (jsBank b) false)
  Ref.write t env.saveTimer

-- ------------------------------------------------------------------ オーディオ
masterGain :: Effect Number
masterGain = do
  v <- D.getValue =<< D.qs "#masterVol"
  let x = fromMaybe 70.0 (N.fromString v) / 100.0
  pure (x * x * 1.4)

updateAudioBadge :: Effect Unit
updateAudioBadge = do
  b <- D.qs "#audioState"
  st <- Au.audioState
  sr <- Au.sampleRate
  D.setText b case st of
    "running" -> "音声: 動作中 " <> show (truncI sr) <> " Hz"
    "suspended" -> "音声: 一時停止"
    _ -> "音声: 未開始 (クリックで開始)"
  D.setClass b "on" (st == "running")

-- | 音声を始めて、準備ができたら k
ensureAudio :: Env -> Effect Unit -> Effect Unit
ensureAudio env k =
  Au.ensureImpl (jsBank <$> Ref.read env.bank) masterGain updateAudioBadge
    (\msg -> showErrors [ "オーディオの初期化に失敗しました: " <> msg ])
    k

-- | MML のイベントをワークレットへ送る形にする (ドラムは音色・音程・定位をドラム音色から取る)
toEngineEvent :: Array Patch -> Mml.Event -> Number -> Au.EngineEvent
toEngineEvent bank ev t
  | not ev.on = { t, on: false, v: ev.v, note: 0, gain: 0.0, pan: 64, patch: 0 }
  | ev.drum >= 0 =
      let
        id = drumFirst + ev.drum
        p = fromMaybe (preset id) (A.index bank id)
      in
        { t, on: true, v: ev.v, note: p.note, gain: ev.gain, pan: p.pan, patch: id }
  | otherwise = { t, on: true, v: ev.v, note: ev.note, gain: ev.gain, pan: ev.pan, patch: if isJust (A.index bank ev.patch) then ev.patch else 0 }

-- ------------------------------------------------------------------ MML プレイヤー
showErrors :: Array String -> Effect Unit
showErrors list = do
  el <- D.qs "#mmlErrors"
  if A.null list then do
    D.setHidden el true
    D.setText el ""
  else do
    D.setHidden el false
    D.setText el (S.joinWith "\n" list)

compileSong :: Env -> Effect Mml.Song
compileSong env = do
  text <- D.getValue =<< D.qs "#mml"
  bank <- Ref.read env.bank
  let
    song = Mml.compile text
    missing = A.nub (A.mapMaybe (\e -> if e.on && e.drum < 0 && isNothing (A.index bank e.patch) then Just e.patch else Nothing) song.events)
    errs = missing <#> \m -> "音色 @" <> show m <> " は存在しないため @0 で鳴らします (@0〜@" <> show (bankSize - 1) <> ")"
  pure song { errors = song.errors <> errs }

play :: Env -> Number -> Effect Unit
play env from0 = do
  let from1 = if from0 > 0.0 then from0 else 0.0
  song <- compileSong env
  showErrors song.errors
  if A.null song.events then showErrors (song.errors <> [ "演奏する音符がありません" ])
  else ensureAudio env do
    stop env
    let fromSec = if from1 >= song.duration then 0.0 else from1
    now <- Au.currentTime
    Ref.write (Just song) env.song
    Ref.write (now + 0.12 - fromSec) env.startTime
    let
      skip i = case A.index song.events i of
        Just e | e.time < fromSec - 1.0e-9 -> skip (i + 1)
        _ -> i
    Ref.write (skip 0) env.cursor
    Ref.write 0.0 env.loopOffset
    Ref.write true env.playing
    buildTrackMonitor env song
    schedule env
    t <- D.setInterval 25 (schedule env)
    Ref.write t env.timer
    btn <- D.qs "#btnPlay"
    D.setClass btn "active" true

stop :: Env -> Effect Unit
stop env = do
  clearIntervalRef env.timer
  pl <- Ref.read env.playing
  when pl $ Au.postStop (A.range 0 (seqVoices - 1))
  Ref.write false env.playing
  Ref.write [] env.uiQueue
  tv <- Ref.read env.tracks
  for_ tv \t -> Ref.modify_ (_ { label = Nothing, midi = Nothing, notes = Map.empty }) t.st
  btn <- D.qs "#btnPlay"
  D.setClass btn "active" false
  where
  clearIntervalRef r = do
    t <- Ref.read r
    when (t /= 0) $ clearIntervalImpl t
    Ref.write 0 r

foreign import clearIntervalImpl :: Int -> Effect Unit

-- | 先読みしたイベントを集める (純粋な計算): 進んだ位置と送るイベント
type SchedOut = { cursor :: Int, loopOffset :: Number, batch :: Array { t :: Number, ev :: Mml.Event } }

collect :: Mml.Song -> Number -> Number -> Boolean -> Int -> Number -> SchedOut
collect song start horizon loop = go []
  where
  n = A.length song.events
  go acc c lo
    | c >= n =
        if loop && song.duration > 0.0 then go acc 0 (lo + song.duration)
        else { cursor: c, loopOffset: lo, batch: acc }
    | otherwise = case A.index song.events c of
        Nothing -> { cursor: c, loopOffset: lo, batch: acc }
        Just ev ->
          let t = start + lo + ev.time
          in
            if t > horizon then { cursor: c, loopOffset: lo, batch: acc }
            else go (A.snoc acc { t, ev }) (c + 1) lo

-- | 先読みしてワークレットへ時刻指定のイベントを送る
schedule :: Env -> Effect Unit
schedule env = do
  pl <- Ref.read env.playing
  ms <- Ref.read env.song
  hn <- Au.hasNode
  case ms of
    Just song | pl && hn -> do
      sr <- Au.sampleRate
      now <- Au.currentTime
      hidden <- D.docHidden
      loop <- D.getChecked =<< D.qs "#chkLoop"
      start <- Ref.read env.startTime
      c0 <- Ref.read env.cursor
      lo0 <- Ref.read env.loopOffset
      bank <- Ref.read env.bank
      -- 背景タブではタイマーが間引かれるので多めに
      let out = collect song start (now + (if hidden then 1.5 else 0.3)) loop c0 lo0
      Ref.write out.cursor env.cursor
      Ref.write out.loopOffset env.loopOffset
      Au.postEvents (out.batch <#> \b -> toEngineEvent bank b.ev (N.round (b.t * sr)))
      unless (A.null out.batch) $ Ref.modify_ (_ <> map (\b -> { time: b.t, ev: b.ev }) out.batch) env.uiQueue
      when (not loop && out.cursor >= A.length song.events && now > start + out.loopOffset + song.duration + 0.3) $ stop env
    _ -> pure unit

buildTrackMonitor :: Env -> Mml.Song -> Effect Unit
buildTrackMonitor env song = do
  box <- D.qs "#tracks"
  D.setHTML box ""
  views <- for' song.tracks \t -> do
    row <- D.createElement "div"
    D.setClassName row "trow"
    let color = trackColor t.name
    D.setHTML row ("<span class=\"tname\" style=\"background:" <> color <> "\">" <> t.name <> "</span>"
      <> "<span class=\"ticon\"></span><span class=\"tpatch\"></span><span class=\"tnote mono\">-</span><span class=\"tmeter\"><i></i></span>")
    D.appendChild box row
    let q s = fromMaybe row <<< toMaybe <$> D.qsIn row s
    elPatch <- q ".tpatch"
    elIcon <- q ".ticon"
    elNote <- q ".tnote"
    elMeter <- q ".tmeter i"
    st <- Ref.new emptyTrackState
    pure { name: t.name, color, rhythm: t.rhythm, elPatch, elIcon, elNote, elMeter, st }
  Ref.write views env.tracks
  where
  for' xs f = A.foldM (\acc x -> A.snoc acc <$> f x) [] xs

drumChar :: Int -> String
drumChar d = SCU.slice d (d + 1) Mml.drums

updatePlayerUI :: Env -> Number -> Effect Unit
updatePlayerUI env now = do
  q <- Ref.read env.uiQueue
  tv <- Ref.read env.tracks
  -- 鳴った時刻を過ぎたイベントを画面に反映
  let { init: due, rest } = A.span (\x -> x.time <= now) q
  unless (A.null due) do
    Ref.write rest env.uiQueue
    foreachE due \{ ev } -> case A.find (\t -> t.name == ev.track) tv of
      Nothing -> pure unit
      Just t -> Ref.modify_ (applyEv ev) t.st
  bank <- Ref.read env.bank
  foreachE tv \t -> do
    st0 <- Ref.read t.st
    let
      st1 = if t.rhythm || isNothing st0.midi then st0 { level = st0.level * (if t.rhythm then 0.85 else 0.9) } else st0
      ptext = case st1.patch of
        Nothing -> ""
        Just pid ->
          let nm = maybe' "" _.name (A.index bank pid)
          in if isDrum pid then "ドラム " <> nm else "@" <> show pid <> " " <> maybe' "?" _.name (A.index bank pid)
      ikey = maybe' "" Icons.keyOfPatch st1.patch
      ntext = case st1.label of
        Just l | not (t.rhythm && st1.level < 0.05) -> l
        _ -> "-"
    D.setText t.elPatch ptext
    when (ikey /= st1.iconKey) $ D.setHTML t.elIcon (if ikey == "" then "" else Icons.svg ikey 18)
    D.setText t.elNote ntext
    D.setStyle t.elMeter "width" (show (truncI (N.round (clampN 0.0 1.0 st1.level * 100.0))) <> "%")
    Ref.write st1 { iconKey = ikey, ptext = ptext } t.st
  ms <- Ref.read env.song
  case ms of
    Nothing -> pure unit
    Just song -> do
      pl <- Ref.read env.playing
      start <- Ref.read env.startTime
      loop <- D.getChecked =<< D.qs "#chkLoop"
      let
        e0 = if pl then max 0.0 (now - start) else 0.0
        e1 = if loop && song.duration > 0.0 then fmodN e0 song.duration else e0
        el = min e1 song.duration
      pos <- D.qs "#position"
      D.setText pos (fmtTime el <> " / " <> fmtTime song.duration)
  where
  maybe' :: forall a b. b -> (a -> b) -> Maybe a -> b
  maybe' d f m = case m of
    Just x -> f x
    Nothing -> d
  applyEv ev st =
    let
      st1 =
        if ev.on then
          if ev.drum >= 0 then st { level = ev.gain, label = Just (drumChar ev.drum), patch = Just (drumFirst + ev.drum) }
          else st { level = ev.gain, notes = Map.insert ev.v ev.note st.notes, patch = Just ev.patch }
        else if ev.drum < 0 && Map.lookup ev.v st.notes == Just ev.note then st { notes = Map.delete ev.v st.notes }
        else st
    in
      if ev.drum >= 0 then st1
      else
        let
          ns = A.sort (A.fromFoldable (Map.values st1.notes))
        in
          case A.head ns of
            Nothing -> st1 { midi = Nothing, label = Nothing }
            Just lo -> st1 { midi = Just lo, label = Just (noteName lo <> (if A.length ns > 1 then "+" <> show (A.length ns - 1) else "")) }

fmodN :: Number -> Number -> Number
fmodN a b = a - b * N.trunc (a / b)

fmtTime :: Number -> String
fmtTime t =
  let
    s = toFixed 1 (fmodN t 60.0)
  in
    show (Int.floor (t / 60.0)) <> ":" <> padStart 4 s
  where
  padStart n s = if S.length s >= n then s else padStart n ("0" <> s)

-- ------------------------------------------------------------------ WAV 書き出し
safeName :: String -> String
safeName s = S.trim (Re.replace (Re.unsafeRegex "[\\\\/:*?\"<>|「」]" Re.global) "" s)

exportWav :: Env -> Effect Unit
exportWav env = do
  song <- compileSong env
  showErrors song.errors
  if A.null song.events then showErrors (song.errors <> [ "演奏する音符がありません" ])
  else do
    btn <- D.qs "#btnWav"
    D.setDisabled btn true
    D.setText btn "書き出し中…"
    bank <- Ref.read env.bank
    g <- masterGain
    sel <- D.qs "#songSelect"
    txt <- D.selectedText sel
    let
      base = safeName (if txt == "" then "song" else txt)
      done = do
        D.setDisabled btn false
        D.setText btn "WAV 書き出し"
    Au.renderWavImpl (jsBank bank) (song.events <#> \e -> toEngineEvent bank e e.time) song.duration g
      (\blob -> do
        D.downloadBlobImpl ((if base == "" then "fm-song" else base) <> ".wav") blob
        done)
      (\msg -> do
        showErrors [ "WAV 書き出しに失敗しました: " <> msg ]
        done)

-- ------------------------------------------------------------------ 音色エディタ
paramRow :: Env -> ParamDef -> (Int -> Patch -> Maybe Number) -> (Number -> Patch -> Patch) -> Effect D.Element
paramRow env def get set = do
  row <- D.createElement "label"
  D.setClassName row "prow"
  D.setTitle row def.tip
  name <- D.createElement "span"
  D.setClassName name "plabel"
  D.setText name def.label
  range <- D.createElement "input"
  D.setAttr range "type" "range"
  D.setAttr range "min" (fmtNum def.min)
  D.setAttr range "max" (fmtNum def.max)
  D.setAttr range "step" (fmtNum def.step)
  val <- D.createElement "span"
  D.setClassName val "pval mono"
  D.on range "input" \_ -> do
    v <- fromMaybe 0.0 <<< N.fromString <$> D.getValue range
    modifyCur env (set v)
    D.setText val (def.fmt v)
    onPatchEdited env
  -- ダブルクリックで数値を直接入力
  D.on val "dblclick" \e -> do
    D.preventDefault e
    cur <- D.getValue range
    ans <- D.prompt (def.label <> " (" <> fmtNum def.min <> "〜" <> fmtNum def.max <> ")") cur
    case N.fromString =<< toMaybe ans of
      Just v | N.isFinite v -> do
        D.setValue range (fmtNum (clampN def.min def.max v))
        D.dispatch range "input"
      _ -> pure unit
  D.appendChild row name
  D.appendChild row range
  D.appendChild row val
  for_ def.unit \u -> do
    us <- D.createElement "span"
    D.setClassName us "punit"
    D.setText us u
    D.appendChild row us
  addUpdater env do
    i <- Ref.read env.curPatch
    p <- curPatchOf env
    let v = get i p
    when def.drum $ D.setHidden row (isNothing v)
    for_ v \x -> do
      D.setValue range (fmtNum x)
      D.setText val (def.fmt x)
  pure row

addUpdater :: Env -> Effect Unit -> Effect Unit
addUpdater env u = Ref.modify_ (_ `A.snoc` u) env.updaters

buildEditor :: Env -> Effect Unit
buildEditor env = do
  algSel <- D.qs "#alg"
  forE 0 8 \a -> D.addOption algSel (show a) (show a)
  D.on algSel "change" \_ -> do
    v <- D.getValue algSel
    modifyCur env (_ { alg = fromMaybe 0 (Int.fromString v) })
    onPatchEdited env
  addUpdater env do
    p <- curPatchOf env
    D.setValue algSel (show p.alg)
  gp <- D.qs "#gparams"
  for_ globalParams \def -> D.appendChild gp =<< paramRow env def (getGlobal def.key) (setGlobal def.key)
  ops <- D.qs "#ops"
  forE 0 4 \i -> do
    col <- D.createElement "div"
    D.setClassName col "op"
    D.setHTML col ("<div class=\"ophead\"><span class=\"opname\">OP" <> show (i + 1) <> "</span><span class=\"oprole\"></span>"
      <> "<label class=\"check am\" title=\"LFO のトレモロをこの OP に掛ける\"><input type=\"checkbox\"> AM</label></div>"
      <> "<canvas class=\"env\"></canvas>"
      <> "<label class=\"prow wave\" title=\"オペレータの波形\"><span class=\"plabel\">波形</span><select></select></label>")
    waveSel <- fromMaybe col <<< toMaybe <$> D.qsIn col ".wave select"
    forWithIndex_ waveNames \k w -> D.addOption waveSel w (show k)
    let modOp f = modifyCur env \p -> p { ops = fromMaybe p.ops (A.modifyAt i f p.ops) }
    let opOf p = fromMaybe (at' p.ops) (A.index p.ops i)
    D.on waveSel "change" \_ -> do
      v <- D.getValue waveSel
      modOp (_ { wave = fromMaybe 0 (Int.fromString v) })
      onPatchEdited env
    addUpdater env do
      p <- curPatchOf env
      D.setValue waveSel (show (opOf p).wave)
    for_ opParams \def ->
      D.appendChild col =<< paramRow env def (\_ p -> Just (getOp def.key (opOf p)))
        (\v p -> p { ops = fromMaybe p.ops (A.modifyAt i (setOp def.key (truncI v)) p.ops) })
    am <- fromMaybe col <<< toMaybe <$> D.qsIn col ".am input"
    D.on am "change" \_ -> do
      c <- D.getChecked am
      modOp (_ { am = c })
      onPatchEdited env
    addUpdater env do
      p <- curPatchOf env
      D.setChecked am (opOf p).am
    D.appendChild ops col
  where
  at' xs = case A.head xs of
    Just o -> o
    Nothing -> (preset 0).ops `unsafeHead` unit
  unsafeHead xs _ = case A.head xs of
    Just o -> o
    Nothing -> { ar: 0, dr: 0, sr: 0, rr: 0, sl: 0, tl: 127, ks: 0, mul: 1, dt: 0, am: false, wave: 0 }

patchLabel :: Array Patch -> Int -> String
patchLabel bank i =
  let nm = maybe "" _.name (A.index bank i)
  in if isDrum i then "R:" <> SCU.slice (i - drumFirst) (i - drumFirst + 1) drumKeys <> "  " <> nm else "@" <> show i <> "  " <> nm

refreshPatchSelect :: Env -> Effect Unit
refreshPatchSelect env = do
  sel <- D.qs "#patchSelect"
  D.setHTML sel ""
  bank <- Ref.read env.bank
  forWithIndex_ patchFamilies \f fam -> do
    g <- D.addOptGroup sel (fam <> " (@" <> show (f * 8) <> "〜@" <> show (f * 8 + 7) <> ")")
    forE (f * 8) (f * 8 + 8) \i -> D.addOption g (patchLabel bank i) (show i)
  g <- D.addOptGroup sel ("ドラム (リズムトラック R、@" <> show drumFirst <> "〜@" <> show (bankSize - 1) <> ")")
  forE drumFirst bankSize \i -> D.addOption g (patchLabel bank i) (show i)
  D.setValue sel <<< show =<< Ref.read env.curPatch

refreshEditor :: Env -> Effect Unit
refreshEditor env = do
  p <- curPatchOf env
  i <- Ref.read env.curPatch
  nameEl <- D.qs "#patchName"
  D.setValue nameEl p.name
  icon <- D.qs "#patchIcon"
  D.setHTML icon (Icons.svg (Icons.keyOfPatch i) 28)
  us <- Ref.read env.updaters
  foreachE us identity
  clip <- Ref.read env.clipboard
  paste <- D.qs "#btnPaste"
  D.setDisabled paste (isNothing clip)
  drawPatchVisuals env

onPatchEdited :: Env -> Effect Unit
onPatchEdited env = do
  i <- Ref.read env.curPatch
  p <- curPatchOf env
  Au.postPatch i (Au.patchToJS (isDrum i) p)
  saveBank env
  drawPatchVisuals env

syncAllPatches :: Env -> Effect Unit
syncAllPatches env = do
  b <- Ref.read env.bank
  Au.postPatches (jsBank b)
  saveBank env

selectPatch :: Env -> Int -> Effect Unit
selectPatch env i = do
  let c = clampI 0 (bankSize - 1) i
  Ref.write c env.curPatch
  sel <- D.qs "#patchSelect"
  D.setValue sel (show c)
  refreshEditor env

carriers :: Array (Array Int)
carriers = [ [ 3 ], [ 3 ], [ 3 ], [ 3 ], [ 1, 3 ], [ 1, 2, 3 ], [ 1, 2, 3 ], [ 0, 1, 2, 3 ] ]

type AlgLayout = { pos :: Array (Tuple Number Number), edges :: Array (Tuple Int Int) }

algLayout :: Array AlgLayout
algLayout =
  [ { pos: [ p 0 0, p 1 0, p 2 0, p 3 0 ], edges: [ e 0 1, e 1 2, e 2 3 ] }
  , { pos: [ p 0 0, p 0 1, p 1 0.5, p 2 0.5 ], edges: [ e 0 2, e 1 2, e 2 3 ] }
  , { pos: [ p 1 0, p 0 1, p 1 1, p 2 0.5 ], edges: [ e 1 2, e 0 3, e 2 3 ] }
  , { pos: [ p 0 0, p 1 0, p 1 1, p 2 0.5 ], edges: [ e 0 1, e 1 3, e 2 3 ] }
  , { pos: [ p 0 0, p 1 0, p 0 1, p 1 1 ], edges: [ e 0 1, e 2 3 ] }
  , { pos: [ p 0 1, p 1 0, p 1 1, p 1 2 ], edges: [ e 0 1, e 0 2, e 0 3 ] }
  , { pos: [ p 0 0, p 1 0, p 1 1, p 1 2 ], edges: [ e 0 1 ] }
  , { pos: [ p 0 0, p 0 1, p 0 2, p 0 3 ], edges: [] }
  ]
  where
  p :: forall a. ToNum a => Int -> a -> Tuple Number Number
  p x y = Tuple (toN x) (toNum y)
  e = Tuple

class ToNum a where
  toNum :: a -> Number

instance ToNum Int where
  toNum = toN

instance ToNum Number where
  toNum = identity

drawPatchVisuals :: Env -> Effect Unit
drawPatchVisuals env = do
  p <- curPatchOf env
  svg <- D.qs "#algSvg"
  drawAlg svg p
  let car = at [] p.alg carriers
  cols <- D.qsa "#ops .op"
  forWithIndex_ cols \i col -> do
    let isCar = A.elem i car
    D.setClass col "carrier" isCar
    role <- D.qsIn col ".oprole"
    for_ (toMaybe role) \r -> D.setText r (if isCar then "キャリア" else "モジュレータ")
    cv <- D.qsIn col "canvas.env"
    for_ (toMaybe cv) \c -> for_ (A.index p.ops i) \o -> drawEnv c o isCar

n2 :: Number -> String
n2 = fmtNum

drawAlg :: D.Element -> Patch -> Effect Unit
drawAlg svg patch = do
  let
    alg = patch.alg
    fb = patch.fb
    lay = fromMaybe { pos: [], edges: [] } (A.index algLayout alg)
    car = at [] alg carriers
    bw = 34.0
    bh = 22.0
    cx = 58.0
    cy = 30.0
    pad = 12.0
    top = 20.0
    maxCol = fromMaybe 0.0 (maximum (map (\(Tuple x _) -> x) lay.pos))
    maxRow = fromMaybe 0.0 (maximum (map (\(Tuple _ y) -> y) lay.pos))
    busX = pad + maxCol * cx + bw + 18.0
    w = busX + 46.0
    h = top + maxRow * cy + bh + 10.0
    box i = case A.index lay.pos i of
      Just (Tuple x y) -> { x: pad + x * cx, y: top + y * cy }
      Nothing -> { x: 0.0, y: 0.0 }
    edges = lay.edges <#> \(Tuple a b) ->
      let
        aa = box a
        bb = box b
        x1 = aa.x + bw
        y1 = aa.y + bh / 2.0
        x2 = bb.x
        y2 = bb.y + bh / 2.0
        mx = x2 - 9.0
      in
        if N.abs (y1 - y2) < 0.5 then "<path d=\"M" <> n2 x1 <> "," <> n2 y1 <> " H" <> n2 (x2 - 1.0) <> "\" class=\"wire\" marker-end=\"url(#arr)\"/>"
        else "<path d=\"M" <> n2 x1 <> "," <> n2 y1 <> " H" <> n2 mx <> " V" <> n2 y2 <> " H" <> n2 (x2 - 1.0) <> "\" class=\"wire\" marker-end=\"url(#arr)\"/>"
    ys = car <#> \i -> (box i).y + bh / 2.0
    outs = car <#> \i -> let bb = box i in "<path d=\"M" <> n2 (bb.x + bw) <> "," <> n2 (bb.y + bh / 2.0) <> " H" <> n2 busX <> "\" class=\"wire out\"/>"
    yMin = fromMaybe 0.0 (minimum ys)
    yMax = fromMaybe 0.0 (maximum ys)
    midY = (yMin + yMax) / 2.0
    f = box 0
    fbS =
      if fb > 0 then
        "<path d=\"M" <> n2 (f.x + bw - 6.0) <> "," <> n2 f.y <> " V" <> n2 (f.y - 9.0) <> " H" <> n2 (f.x + 6.0) <> " V" <> n2 (f.y - 1.0) <> "\" class=\"wire fb\" marker-end=\"url(#arr)\"/>"
          <> "<text x=\"" <> n2 (f.x + bw + 2.0) <> "\" y=\"" <> n2 (f.y - 6.0) <> "\" class=\"fblabel\">FB" <> show fb <> "</text>"
      else ""
    boxes = A.range 0 3 <#> \i ->
      let
        bb = box i
        noise = maybe false (\o -> o.wave == 5) (A.index patch.ops i)
      in
        "<rect x=\"" <> n2 bb.x <> "\" y=\"" <> n2 bb.y <> "\" width=\"" <> n2 bw <> "\" height=\"" <> n2 bh <> "\" rx=\"4\" class=\""
          <> (if A.elem i car then "obox car" else "obox") <> (if noise then " noise" else "") <> "\"/>"
          <> "<text x=\"" <> n2 (bb.x + bw / 2.0) <> "\" y=\"" <> n2 (bb.y + bh / 2.0 + 4.0) <> "\" class=\"olabel\">" <> (if noise then show (i + 1) <> "N" else show (i + 1)) <> "</text>"
    s = "<defs><marker id=\"arr\" viewBox=\"0 0 6 6\" refX=\"5.5\" refY=\"3\" markerWidth=\"6\" markerHeight=\"6\" orient=\"auto\">"
      <> "<path d=\"M0,0 L6,3 L0,6 z\" class=\"arrow\"/></marker></defs>"
      <> S.joinWith "" edges
      <> S.joinWith "" outs
      <> "<path d=\"M" <> n2 busX <> "," <> n2 yMin <> " V" <> n2 yMax <> "\" class=\"wire out\"/>"
      <> "<path d=\"M" <> n2 busX <> "," <> n2 midY <> " H" <> n2 (busX + 14.0) <> "\" class=\"wire out\" marker-end=\"url(#arr)\"/>"
      <> "<text x=\"" <> n2 (busX + 17.0) <> "\" y=\"" <> n2 (midY + 4.0) <> "\" class=\"outlabel\">OUT</text>"
      <> fbS
      <> S.joinWith "" boxes
  D.setAttr svg "viewBox" ("0 0 " <> n2 w <> " " <> n2 h)
  D.setHTML svg s

-- | ワークレットと同じ計算でエンベロープの形をプレビューする (横軸 2 秒、1.2 秒でキーオフ)
envCurve :: Op -> { out :: Array Number, onN :: Int }
envCurve o =
  let
    note = 60.0
    sr = 2000.0
    onN = 2400
    total = 4000
    ksb = max 0.0 ((note - 36.0) / 12.0) * toN o.ks * 0.5
    atk r = if r <= 0.0 then infinity else if r >= 31.0 then 0.0 else 8.0 * N.pow 2.0 (-(r - 1.0) / 2.0)
    dec r = if r <= 0.0 then 0.0 else 96.0 / (16.0 * N.pow 2.0 (-(min r 31.0 - 1.0) / 2.0) * sr)
    ta = atk (if o.ar > 0 then toN o.ar + ksb else 0.0)
    arK = if ta == 0.0 then 1.0 else if ta == infinity then 0.0 else min 1.0 (4.6 / (ta * sr))
    drD = dec (if o.dr > 0 then toN o.dr + ksb else 0.0)
    srD = dec (if o.sr > 0 then toN o.sr + ksb else 0.0)
    rrD = dec (toN o.rr * 2.0 + 1.0 + ksb)
    slDb = if o.sl >= 15 then 93.0 else toN o.sl * 3.0
    tlA = toN o.tl * 0.75
    step { env, stage } i =
      let
        stage1 = if i == onN && stage /= 0 then 4 else stage
      in
        case stage1 of
          1 -> let e = env - (env + 1.0) * arK in if e <= 0.0 then { env: 0.0, stage: 2 } else { env: e, stage: 1 }
          2 -> let e = env + drD in if e >= slDb then { env: slDb, stage: 3 } else { env: e, stage: 2 }
          3 -> let e = env + srD in if e >= 96.0 then { env: 96.0, stage: 0 } else { env: e, stage: 3 }
          4 -> let e = env + rrD in if e >= 96.0 then { env: 96.0, stage: 0 } else { env: e, stage: 4 }
          _ -> { env, stage: stage1 }
    out = STA.run do
      arr <- STA.new
      st <- STRef.new { env: 96.0, stage: 1 }
      ST.for 0 total \i -> do
        s <- STRef.read st
        let s1 = step s i
        void $ STRef.write s1 st
        void $ STA.push (min 96.0 (s1.env + tlA)) arr
      pure arr
  in
    { out, onN }
  where
  infinity = 1.0e300


fitCanvas :: D.Element -> Effect { w :: Number, h :: Number, g :: C.Ctx }
fitCanvas cv = do
  dpr <- D.devicePixelRatio
  cw <- D.clientWidth cv
  ch <- D.clientHeight cv
  let
    w = max 1 (truncI (N.round (cw * dpr)))
    h = max 1 (truncI (N.round (ch * dpr)))
  C.setCanvasSize cv w h
  g <- C.getContext cv
  pure { w: toN w, h: toN h, g }

drawEnv :: D.Element -> Op -> Boolean -> Effect Unit
drawEnv cv op isCar = do
  { w, h, g } <- fitCanvas cv
  dpr <- D.devicePixelRatio
  C.clearRect g 0.0 0.0 w h
  let
    { out, onN } = envCurve op
    len = toN (A.length out)
    kx = (toN onN / len) * w
  C.setStroke g "rgba(0,0,0,0.12)"
  C.setLineWidth g 1.0
  C.beginPath g
  C.moveTo g kx 0.0
  C.lineTo g kx h
  C.stroke g
  C.beginPath g
  forE 0 (truncI w) \x -> do
    let
      v = at 96.0 (Int.floor ((toN x / w) * len)) out
      y = h - 2.0 - (1.0 - v / 96.0) * (h - 4.0)
    if x == 0 then C.moveTo g (toN x) y else C.lineTo g (toN x) y
  C.lineTo g w h
  C.lineTo g 0.0 h
  C.closePath g
  let col = if isCar then "13,148,136" else "217,119,6"
  C.setFill g ("rgba(" <> col <> ",0.18)")
  C.fill g
  C.setStroke g ("rgb(" <> col <> ")")
  C.setLineWidth g (1.5 * dpr)
  C.stroke g

-- ------------------------------------------------------------------ 鍵盤・ドラムパッド
kbdLow :: Int
kbdLow = 36

kbdHigh :: Int
kbdHigh = 96

allocVoice :: Env -> Effect Int
allocVoice env = do
  held <- Ref.read env.held
  lastUse <- Ref.read env.voiceLastUse
  let
    busy = Map.fromFoldable (map (\(Tuple k v) -> Tuple v k) (Map.toUnfoldable held :: Array (Tuple HeldKey Int)))
    use v = fromMaybe 0 (Map.lookup v lastUse)
    pick ok = foldl (\best v -> if ok v && (best < 0 || use v < use best) then v else best) (-1) (A.range keyVoiceStart (numVoices - 1))
    free = pick (\v -> not (Map.member v busy))
  best <- if free >= 0 then pure free
    else do
      -- すべて押さえられている → 一番古いものを奪う
      let b = pick (const true)
      for_ (Map.lookup b busy) \k -> Ref.modify_ (Map.delete k) env.held
      pure b
  c <- Ref.modify (_ + 1) env.useCounter
  Ref.modify_ (Map.insert best c) env.voiceLastUse
  pure best

-- | key: 押さえているものの識別子。patch/note/pan を指定して鳴らす
voiceOn :: Env -> HeldKey -> Int -> Int -> Int -> Effect Unit
voiceOn env key patch note pan = do
  h <- Ref.read env.held
  unless (Map.member key h) do
    v <- allocVoice env
    Ref.modify_ (Map.insert key v) env.held
    ensureAudio env do
      h2 <- Ref.read env.held
      -- 初期化を待つ間に離されていなければ鳴らす
      when (Map.lookup key h2 == Just v) do
        vel <- fromMaybe 100.0 <<< N.fromString <$> (D.getValue =<< D.qs "#velocity")
        Au.postEvents [ { t: 0.0, on: true, v, note, gain: N.pow (vel / 127.0) 1.5, pan, patch } ]

voiceOff :: Env -> HeldKey -> Effect Unit
voiceOff env key = do
  h <- Ref.read env.held
  for_ (Map.lookup key h) \v -> do
    Ref.modify_ (Map.delete key) env.held
    Au.postEvents [ { t: 0.0, on: false, v, note: 0, gain: 0.0, pan: 64, patch: 0 } ]

kbdNoteOn :: Env -> Int -> Effect Unit
kbdNoteOn env note = when (note >= 0 && note <= 127) do
  p <- Ref.read env.curPatch
  voiceOn env (KNote note) p note 64

kbdNoteOff :: Env -> Int -> Effect Unit
kbdNoteOff env note = voiceOff env (KNote note)

isBlack :: Int -> Boolean
isBlack n = A.elem (n `mod` 12) [ 1, 3, 6, 8, 10 ]

buildKeyboard :: Env -> Effect Unit
buildKeyboard env = do
  kb <- D.qs "#keyboard"
  let
    whites = A.filter (not <<< isBlack) (A.range kbdLow kbdHigh)
    ww = 100.0 / toN (A.length whites)
    pct x = numStr x <> "%"
  wiRef <- Ref.new 0
  forE kbdLow (kbdHigh + 1) \n -> do
    k <- D.createElement "div"
    D.setData k "note" (show n)
    wi <- toN <$> Ref.read wiRef
    if isBlack n then do
      D.setClassName k "key black"
      D.setStyle k "left" (pct (wi * ww - ww * 0.32))
      D.setStyle k "width" (pct (ww * 0.64))
    else do
      D.setClassName k "key white"
      D.setStyle k "left" (pct (wi * ww))
      D.setStyle k "width" (pct ww)
      when (n `mod` 12 == 0) $ D.setHTML k ("<span>" <> noteName n <> "</span>")
      Ref.modify_ (_ + 1) wiRef
    D.appendChild kb k
    Ref.modify_ (_ `A.snoc` Tuple n k) env.keyEls
  -- マウス・タッチ: ドラッグでグリッサンド
  pointers <- Ref.new (Map.empty :: Map.Map Int (Maybe Int))
  let
    noteAt x y = do
      el <- toMaybe <$> D.elementFromPoint x y
      case el of
        Nothing -> pure Nothing
        Just e -> do
          inside <- D.contains kb e
          a <- D.closestAttr e ".key" "data-note"
          pure if inside && a /= "" then Int.fromString a else Nothing
  D.on kb "pointerdown" \e -> do
    mn <- noteAt (D.evX e) (D.evY e)
    for_ mn \n -> do
      D.preventDefault e
      D.setPointerCapture kb (D.evPointerId e)
      Ref.modify_ (Map.insert (D.evPointerId e) (Just n)) pointers
      kbdNoteOn env n
  D.on kb "pointermove" \e -> do
    ps <- Ref.read pointers
    for_ (Map.lookup (D.evPointerId e) ps) \old -> do
      n <- noteAt (D.evX e) (D.evY e)
      when (n /= old) do
        for_ old (kbdNoteOff env)
        Ref.modify_ (Map.insert (D.evPointerId e) n) pointers
        for_ n (kbdNoteOn env)
  let
    up e = do
      ps <- Ref.read pointers
      for_ (Map.lookup (D.evPointerId e) ps) \old -> do
        Ref.modify_ (Map.delete (D.evPointerId e)) pointers
        for_ old (kbdNoteOff env)
  D.on kb "pointerup" up
  D.on kb "pointercancel" up

buildDrumPads :: Env -> Effect Unit
buildDrumPads env = do
  box <- D.qs "#drumPads"
  forE 0 (SCU.length drumKeys) \i -> do
    let k = SCU.slice i (i + 1) drumKeys
    b <- D.createElement "button"
    D.setClassName b "pad"
    D.setHTML b ("<b class=\"mono\">" <> k <> "</b><span>" <> at "" i drumJa <> "</span>")
    D.setTitle b ("R トラックの " <> k <> "。右クリックで音色エディタに表示")
    let id = drumFirst + i
    D.on b "pointerdown" \e -> when (D.evButton e == 0) do
      D.setPointerCapture b (D.evPointerId e)
      D.setClass b "lit" true
      p <- fromMaybe (preset id) <$> getPatch env id
      voiceOn env (KPad i) id p.note p.pan
    let
      up _ = do
        D.setClass b "lit" false
        voiceOff env (KPad i)
    D.on b "pointerup" up
    D.on b "pointercancel" up
    D.on b "contextmenu" \e -> do
      D.preventDefault e
      selectPatch env id
      D.scrollIntoView =<< D.qs ".editor"
    D.appendChild box b

-- | PC キーボード (物理キー位置で判定するので配列に依存しない)
keymap :: Map.Map String Int
keymap = Map.fromFoldable
  [ Tuple "KeyZ" 0, Tuple "KeyS" 1, Tuple "KeyX" 2, Tuple "KeyD" 3, Tuple "KeyC" 4, Tuple "KeyV" 5, Tuple "KeyG" 6, Tuple "KeyB" 7
  , Tuple "KeyH" 8, Tuple "KeyN" 9, Tuple "KeyJ" 10, Tuple "KeyM" 11
  , Tuple "Comma" 12, Tuple "KeyL" 13, Tuple "Period" 14, Tuple "Semicolon" 15, Tuple "Slash" 16
  , Tuple "KeyQ" 12, Tuple "Digit2" 13, Tuple "KeyW" 14, Tuple "Digit3" 15, Tuple "KeyE" 16, Tuple "KeyR" 17, Tuple "Digit5" 18
  , Tuple "KeyT" 19, Tuple "Digit6" 20, Tuple "KeyY" 21, Tuple "Digit7" 22, Tuple "KeyU" 23, Tuple "KeyI" 24, Tuple "Digit9" 25
  , Tuple "KeyO" 26, Tuple "Digit0" 27, Tuple "KeyP" 28
  ]

setupPcKeys :: Env -> Effect Unit
setupPcKeys env = do
  D.onWindow "keydown" \e -> unless (D.isTyping e || D.evCtrl e || D.evAlt e) do
    let code = D.evCode e
    if code == "ArrowLeft" || code == "ArrowRight" then
      unless (D.targetIsRange e) do
        o <- Ref.read env.kbdOctave
        setOctave env (o + (if code == "ArrowRight" then 1 else -1))
        D.preventDefault e
    else for_ (Map.lookup code keymap) \semi -> do
      D.preventDefault e
      ph <- Ref.read env.pcHeld
      unless (D.evRepeat e || Map.member code ph) do
        o <- Ref.read env.kbdOctave
        let note = (o + 1) * 12 + semi
        Ref.modify_ (Map.insert code note) env.pcHeld
        kbdNoteOn env note
  D.onWindow "keyup" \e -> do
    ph <- Ref.read env.pcHeld
    for_ (Map.lookup (D.evCode e) ph) \note -> do
      let ph2 = Map.delete (D.evCode e) ph
      Ref.write ph2 env.pcHeld
      unless (A.elem note (A.fromFoldable (Map.values ph2))) $ kbdNoteOff env note
  D.onWindow "blur" \_ -> do
    ph <- Ref.read env.pcHeld
    for_ (Map.values ph) (kbdNoteOff env)
    Ref.write Map.empty env.pcHeld

setOctave :: Env -> Int -> Effect Unit
setOctave env o = do
  let c = clampI 0 7 o
  Ref.write c env.kbdOctave
  el <- D.qs "#octave"
  D.setText el ("C" <> show c)

updateKeyboardUI :: Env -> Effect Unit
updateKeyboardUI env = do
  tv <- Ref.read env.tracks
  nowRef <- Ref.new (Map.empty :: Map.Map Int String)
  foreachE tv \t -> do
    st <- Ref.read t.st
    for_ (Map.values st.notes) \n -> Ref.modify_ (Map.insert n t.color) nowRef
  held <- Ref.read env.held
  for_ (Map.keys held) case _ of
    KNote n -> Ref.modify_ (Map.insert n kbdColor) nowRef
    _ -> pure unit
  now <- Ref.read nowRef
  last <- Ref.read env.lastKeyState
  els <- Ref.read env.keyEls
  foreachE els \(Tuple n el) -> do
    let c = Map.lookup n now
    unless (Map.lookup n last == c) case c of
      Just col -> do
        D.setClass el "lit" true
        D.setStyle el "--lit" col
      Nothing -> D.setClass el "lit" false
  Ref.write now env.lastKeyState

-- ------------------------------------------------------------------ オシロスコープ
drawScope :: Effect Unit
drawScope = do
  cv <- D.qs "#scope"
  { w, h, g } <- fitCanvas cv
  C.clearRect g 0.0 0.0 w h
  C.setStroke g "rgba(0,0,0,0.10)"
  C.setLineWidth g 1.0
  C.beginPath g
  C.moveTo g 0.0 (h / 2.0)
  C.lineTo g w (h / 2.0)
  C.stroke g
  mb <- toMaybe <$> Au.scopeData
  for_ mb \buf -> do
    dpr <- D.devicePixelRatio
    let
      n = Au.bufLength buf
      span = n / 2
      findStart i
        | i >= n - span = 0
        | Au.bufAt buf (i - 1) < 0.0 && Au.bufAt buf i >= 0.0 = i
        | otherwise = findStart (i + 1)
      start = findStart 1
    C.setStroke g "#0d9488"
    C.setLineWidth g (1.5 * dpr)
    C.beginPath g
    forE 0 (truncI w) \x -> do
      let
        v = Au.bufAt buf (start + Int.floor ((toN x / w) * toN span))
        y = h / 2.0 - v * (h / 2.0) * 0.9
      if x == 0 then C.moveTo g (toN x) y else C.lineTo g (toN x) y
    C.stroke g

frame :: Env -> Effect Unit
frame env = do
  now <- Au.currentTime
  updatePlayerUI env now
  updateKeyboardUI env
  drawScope
  D.requestAnimationFrame \_ -> frame env

-- ------------------------------------------------------------------ 曲の読み込み・保存
-- | 編集中の曲 (MML テキスト) は localStorage に自動保存する
saveSongSoon :: Env -> Effect Unit
saveSongSoon env = do
  D.clearTimeout =<< Ref.read env.saveSongTimer
  t <- D.setTimeout 400 do
    text <- D.getValue =<< D.qs "#mml"
    dirty <- Ref.read env.songDirty
    void $ D.lsSet songKey (jsonStringify { text, dirty })
  Ref.write t env.saveSongTimer

markEdited :: Env -> Effect Unit
markEdited env = do
  Ref.write true env.songDirty
  sel <- D.qs "#songSelect"
  D.setValue sel "-1"
  saveSongSoon env

-- | MML を差し替えて楽譜エディタなどへ知らせる
setSongText :: Env -> String -> Effect Unit
setSongText env text = do
  stop env
  mml <- D.qs "#mml"
  D.setValue mml text
  showErrors []
  let song = Mml.compile text
  Ref.write Nothing env.song
  pos <- D.qs "#position"
  D.setText pos (fmtTime 0.0 <> " / " <> fmtTime song.duration)
  ls <- Ref.read env.songLoaded
  foreachE ls identity

loadSong :: Env -> Int -> Effect Unit
loadSong env i = do
  Ref.write false env.songDirty
  for_ (A.index sampleSongs i) \s -> setSongText env s.mml
  saveSongSoon env

-- | MIDI に書き出すときの GM の楽器番号 (拡張音色は近い GM 楽器、ドラム音色は 0)
gmOf :: Array Patch -> Int -> Int
gmOf bank patch
  | patch < 128 = patch
  | otherwise = case A.index bank patch of
      Just p | p.gm >= 0 -> p.gm
      _ -> case A.index presetBank patch of
        Just p | p.gm >= 0 -> p.gm
        _ -> 0

foreign import readSavedSong :: String -> { ok :: Boolean, text :: String, dirty :: Boolean }

-- ------------------------------------------------------------------ 初期化
init :: Effect AppApi
init = do
  env <- newEnv
  songSel <- D.qs "#songSelect"
  mml <- D.qs "#mml"
  D.addOption songSel "編集中の曲 (自動保存)" "-1"
  groups <- Ref.new ([] :: Array (Tuple String D.Element))
  forWithIndex_ sampleSongs \i s -> do
    gs <- Ref.read groups
    g <- case A.find (\(Tuple n _) -> n == s.group) gs of
      Just (Tuple _ g) -> pure g
      Nothing -> do
        g <- D.addOptGroup songSel s.group
        Ref.modify_ (_ `A.snoc` Tuple s.group g) groups
        pure g
    D.addOption g s.name (show i)
  saved <- readSavedSong <<< fromMaybe "null" <<< toMaybe <$> D.lsGet songKey
  if saved.ok && S.trim saved.text /= "" then do
    Ref.write saved.dirty env.songDirty
    let
      idx = A.findIndex (\s -> s.mml == saved.text) sampleSongs
      ls = case idx of
        Just i | not saved.dirty -> show i
        _ -> "-1"
    Ref.write ls env.lastSel
    D.setValue songSel ls
    setSongText env saved.text
  else do
    D.setValue songSel "0"
    loadSong env 0
  D.on songSel "change" \_ -> do
    v <- D.getValue songSel
    let i = fromMaybe (-1) (Int.fromString v)
    last <- Ref.read env.lastSel
    if i < 0 then D.setValue songSel last
    else do
      dirty <- Ref.read env.songDirty
      ok <- if dirty then D.confirm "編集中の曲を破棄してサンプル曲を読み込みます。よろしいですか?\n(残したい場合は先に「MML 保存」でファイルに保存してください)" else pure true
      if not ok then D.setValue songSel last
      else do
        Ref.write v env.lastSel
        loadSong env i
  D.on mml "input" \_ -> do
    Ref.write "-1" env.lastSel
    markEdited env
  let
    baseName = do
      v <- D.getValue songSel
      t <- D.selectedText songSel
      let s = safeName (if fromMaybe (-1) (Int.fromString v) >= 0 then t else "song")
      pure (if s == "" then "song" else s)
  D.on' "#btnSaveMml" "click" do
    b <- baseName
    text <- D.getValue mml
    D.downloadText (b <> ".mml") (Re.replace (Re.unsafeRegex "\\r?\\n" Re.global) "\r\n" text) "text/plain"
  D.on' "#btnSaveMidi" "click" do
    b <- baseName
    text <- D.getValue mml
    bank <- Ref.read env.bank
    let r = Midi.fromMML text (gmOf bank)
    showErrors r.errors
    D.downloadBytes (b <> ".mid") r.bytes "audio/midi"
  fileMml <- D.qs "#fileMml"
  D.on fileMml "change" \e -> do
    let files = D.evFiles e
    D.setValue fileMml ""
    for_ (A.head files) \f -> do
      dirty <- Ref.read env.songDirty
      ok <- if dirty then D.confirm "編集中の曲を破棄してファイルを読み込みます。よろしいですか?" else pure true
      when ok $ D.readFileBytes f \bytes -> do
        let
          name = D.fileName f
          sig = fromCharCodes (A.take 4 bytes)
          isMidi = Re.test (Re.unsafeRegex "\\.(mid|midi|rmi|smf)$" Re.ignoreCase) name || sig == "MThd" || sig == "RIFF"
          finish = do
            Ref.write "-1" env.lastSel
            markEdited env
        if isMidi then case Midi.toScore bytes { maxParts: 32, keepLeadingRest: false } of
          Left err -> showErrors [ "MIDI ファイルを読み込めませんでした: " <> err ]
          Right { score, warnings } -> do
            let title = Re.replace (Re.unsafeRegex "\\.[^.]+$" Re.noFlags) "" name
            setSongText env (SM.exportMML score (title <> " (MIDI ファイルから変換)"))
            unless (A.null warnings) $ showErrors (map ("MIDI 読み込み: " <> _) warnings)
            finish
        else do
          setSongText env (D.decodeUtf8 bytes)
          finish

  D.on' "#btnPlay" "click" (play env 0.0)
  D.on' "#btnStop" "click" (stop env)
  D.on' "#btnWav" "click" (exportWav env)
  D.on mml "keydown" \e -> do
    let key = D.evKey e
    when (key == "Enter" && D.evCtrl e) do
      D.preventDefault e
      play env 0.0
    when (key == "Escape") do
      D.preventDefault e
      stop env
    -- タブ文字を入力できるように
    when (key == "Tab") do
      D.preventDefault e
      D.insertTab mml
  D.on' "#masterVol" "input" (Au.setMasterGain =<< masterGain)
  D.on' "#audioState" "click" (ensureAudio env (pure unit))
  D.on' "#btnPanic" "click" do
    stop env
    Ref.write Map.empty env.held
    Ref.write Map.empty env.pcHeld
    Au.postPanic

  -- 音色エディタ
  buildEditor env
  refreshPatchSelect env
  refreshEditor env
  patchSel <- D.qs "#patchSelect"
  D.on patchSel "change" \_ -> do
    v <- D.getValue patchSel
    selectPatch env (fromMaybe 0 (Int.fromString v))
  D.on' "#patchPrev" "click" (selectPatch env <<< (_ - 1) =<< Ref.read env.curPatch)
  D.on' "#patchNext" "click" (selectPatch env <<< (_ + 1) =<< Ref.read env.curPatch)
  nameEl <- D.qs "#patchName"
  D.on nameEl "input" \_ -> do
    v <- D.getValue nameEl
    let nm = SCU.take 24 v
    modifyCur env (_ { name = if nm == "" then "Patch" else nm })
    i <- Ref.read env.curPatch
    bank <- Ref.read env.bank
    D.setOptionText patchSel (show i) (patchLabel bank i)
    saveBank env
  D.on' "#btnCopy" "click" do
    p <- curPatchOf env
    Ref.write (Just p) env.clipboard
    flip D.setDisabled false =<< D.qs "#btnPaste"
  let
    afterReplace = do
      onPatchEdited env
      refreshPatchSelect env
      refreshEditor env
  D.on' "#btnPaste" "click" do
    clip <- Ref.read env.clipboard
    for_ clip \c -> do
      i <- Ref.read env.curPatch
      p <- curPatchOf env
      let base = preset i
      modifyCur env \_ -> c
        { gm = base.gm
        , note = if isDrum i then p.note else base.note
        , pan = if isDrum i then p.pan else base.pan
        }
      afterReplace
  D.on' "#btnResetPatch" "click" do
    i <- Ref.read env.curPatch
    modifyCur env \_ -> preset i
    afterReplace
  D.on' "#btnResetAll" "click" do
    ok <- D.confirm "すべての音色 (ドラムを含む) をプリセットに戻します。よろしいですか?"
    when ok do
      Ref.write presetBank env.bank
      syncAllPatches env
      refreshPatchSelect env
      refreshEditor env
  D.on' "#btnExport" "click" do
    b <- Ref.read env.bank
    D.downloadText "fm-bank.json" (Au.stringifyBank (jsBank b) true) "application/json"
  fileImport <- D.qs "#fileImport"
  D.on fileImport "change" \e -> do
    let files = D.evFiles e
    D.setValue fileImport ""
    for_ (A.head files) \f -> D.readFileBytes f \bytes ->
      case readBank (D.decodeUtf8 bytes) of
        Nothing -> D.alert "読み込めませんでした: 音色の配列ではありません"
        Just arr -> do
          Ref.write (bankFrom (if A.length arr == 140 then migrateOld arr else arr)) env.bank
          syncAllPatches env
          refreshPatchSelect env
          refreshEditor env

  -- 鍵盤
  buildKeyboard env
  buildDrumPads env
  setupPcKeys env
  setOctave env =<< Ref.read env.kbdOctave
  D.on' "#octDown" "click" (setOctave env <<< (_ - 1) =<< Ref.read env.kbdOctave)
  D.on' "#octUp" "click" (setOctave env <<< (_ + 1) =<< Ref.read env.kbdOctave)
  D.onWindow "resize" \_ -> drawPatchVisuals env
  updateAudioBadge
  D.requestAnimationFrame \_ -> frame env

  -- 楽譜エディタ向けの窓口
  pure
    { getMML: D.getValue mml
    , setMML: \text -> do
        cur <- D.getValue mml
        when (cur /= text) do
          pl <- Ref.read env.playing
          when pl $ stop env
          D.setValue mml text
          markEdited env
    , play: play env
    , stop: stop env
    , isPlaying: Ref.read env.playing
    , songTime: do
        pl <- Ref.read env.playing
        ms <- Ref.read env.song
        hn <- Au.hasNode
        case ms of
          Just song | pl && hn -> do
            now <- Au.currentTime
            start <- Ref.read env.startTime
            loop <- D.getChecked =<< D.qs "#chkLoop"
            let t = now - start
            pure
              if t < 0.0 then Nothing
              else Just (if loop && song.duration > 0.0 then fmodN t song.duration else t)
          _ -> pure Nothing
    , previewNote: \patch note ms pan -> when (note >= 0 && note <= 127) do
        k <- Ref.modify (_ + 1) env.previewSeq
        p <- getPatch env patch
        voiceOn env (KPreview k) (if isJust p then patch else 0) note pan
        void $ D.setTimeout ms (voiceOff env (KPreview k))
    , previewDrum: \d ms -> do
        k <- Ref.modify (_ + 1) env.previewSeq
        let id = drumFirst + d
        p <- fromMaybe (preset id) <$> getPatch env id
        voiceOn env (KPreview k) id p.note p.pan
        void $ D.setTimeout ms (voiceOff env (KPreview k))
    , patchName: \i -> maybe "?" _.name <$> getPatch env i
    , onSongLoaded: \f -> Ref.modify_ (_ `A.snoc` f) env.songLoaded
    }
