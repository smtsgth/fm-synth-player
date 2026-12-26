-- | 音声の開始と MML プレイヤー (先読みスケジューラ・トラックモニタ)、WAV 書き出し
module App.Player where

import Prelude

import App.Bank (isDrum, preset)
import App.Env (Env, PolyNote, TrackState, emptyTrackState, showErrors)
import App.Visuals (drawRoll, setRollNotes)
import Audio as Au
import Data.Array as A
import Data.Foldable (for_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.Tuple (Tuple(..))
import Data.String as S
import Data.String.Regex (replace) as Re
import Data.String.Regex.Flags (global) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Effect (Effect, foreachE)
import Effect.Ref as Ref
import Icons as Icons
import Mml as Mml
import Presets (Patch, bankSize, centerPan, drumFirst)
import Synth.Types (melodicVoices, seqVoices)
import Util (clampN, kbdHigh, kbdLow, noteName, toFixed, trackColor, truncI)
import Web.Dom as D
import UiText as Txt

-- | マスター音量の欄が読めないときの値 (index.html の初期値と同じ) と、最大の音量 (倍)
defaultMasterVol :: Number
defaultMasterVol = 70.0

maxMasterGain :: Number
maxMasterGain = 1.4

-- | 先読みの設定: 再生を始めるまでの余裕 (秒)、先読みする間隔 (ミリ秒)、どこまで先を送るか (秒。
-- | 背景タブはタイマーが間引かれるので長め)、曲が終わってから次へ進むまでの余韻 (秒)
startDelay :: Number
startDelay = 0.12

scheduleIntervalMs :: Int
scheduleIntervalMs = 25

lookAhead :: Number
lookAhead = 0.3

hiddenLookAhead :: Number
hiddenLookAhead = 1.5

endTailSeconds :: Number
endTailSeconds = 0.3

-- | パートのメーターの下がり方 (1 フレームごとの比) と、ドラムの名前を消す大きさ
drumMeterDecay :: Number
drumMeterDecay = 0.85

meterDecay :: Number
meterDecay = 0.9

meterSilence :: Number
meterSilence = 0.05

-- | ピアノロールに表示する秒数
rollSeconds :: Number
rollSeconds = 1.5

-- | マスター音量のスライダー (0〜100) → 音量。二乗にして耳の感覚に合わせ、最大 maxMasterGain 倍まで上げられる
masterGain :: Effect Number
masterGain = do
  v <- D.getValue =<< D.qs "#masterVol"
  let x = fromMaybe defaultMasterVol (N.fromString v) / 100.0
  pure (x * x * maxMasterGain)

-- | 画面の「音声」の表示を更新する (AudioContext の状態とサンプルレート)
updateAudioBadge :: Effect Unit
updateAudioBadge = do
  b <- D.qs "#audioState"
  st <- Au.audioState
  sr <- Au.sampleRate
  D.setText b case st of
    "running" -> Txt.player.audioRunning { rate: show (truncI sr) }
    "suspended" -> Txt.player.audioSuspended
    _ -> Txt.player.audioNotStarted
  D.setClass b "on" (st == "running")

-- | 音声を始めて、準備ができたら k
ensureAudio :: Env -> Effect Unit -> Effect Unit
ensureAudio env k =
  Au.ensure (Ref.read env.bank) masterGain updateAudioBadge
    (\msg -> showErrors [ Txt.player.audioInitFailed { error: msg } ])
    k

-- | MML のイベントをワークレットへ送る形にする (ドラムは音色・音程・定位をドラム音色から取る)
toEngineEvent :: Array Patch -> Mml.Event -> Number -> Au.EngineEvent
toEngineEvent bank ev t
  | not ev.on = { t, on: false, v: ev.v, note: 0, gain: 0.0, pan: centerPan, patch: 0, modDepth: 0 }
  | ev.drum >= 0 =
      let
        id = drumFirst + ev.drum
        p = fromMaybe (preset id) (A.index bank id)
      in
        { t, on: true, v: ev.v, note: p.note, gain: ev.gain, pan: p.pan, patch: id, modDepth: 0 }
  | otherwise = { t, on: true, v: ev.v, note: ev.note, gain: ev.gain, pan: ev.pan, patch: if isJust (A.index bank ev.patch) then ev.patch else 0, modDepth: ev.modDepth }

-- | 曲の繰り返し。「リスト再生」中は 1 曲を繰り返さず、曲リストの次へ進む
loopOn :: Effect Boolean
loopOn = do
  l <- D.getChecked =<< D.qs "#chkLoop"
  li <- D.getChecked =<< D.qs "#chkList"
  pure (l && not li)

-- | MML 入力欄のテキストを曲にする。音色の指定にはいまの音色バンクを使う
compileSong :: Env -> Effect Mml.Song
compileSong env = do
  text <- D.getValue =<< D.qs "#mml"
  bank <- Ref.read env.bank
  let
    song = Mml.compile text
    missing = A.nub (A.mapMaybe (\e -> if e.on && e.drum < 0 && isNothing (A.index bank e.patch) then Just e.patch else Nothing) song.events)
    errs = missing <#> \m -> Txt.player.missingPatch { patch: show m, last: show (bankSize - 1) }
  pure song { errors = song.errors <> errs }

-- | from0 秒から再生を始める。
-- | MML を読み直し、音声を準備し、再生を一度止めてから、先読みのタイマー (scheduleIntervalMs ごとの schedule) を動かす。
-- | 曲の後ろへ飛んだときは先頭から。ピアノロール用に音符の一覧も作る
play :: Env -> Number -> Effect Unit
play env from0 = do
  let from1 = if from0 > 0.0 then from0 else 0.0
  song <- compileSong env
  showErrors song.errors
  if A.null song.events then showErrors (song.errors <> [ Txt.player.noNotes ])
  else ensureAudio env do
    stop env
    let fromSec = if from1 >= song.duration then 0.0 else from1
    now <- Au.currentTime
    Ref.write (Just song) env.song
    setRollNotes song.events trackColor
    Ref.write (now + startDelay - fromSec) env.startTime
    let
      skip i = case A.index song.events i of
        Just e | e.time < fromSec - 1.0e-9 -> skip (i + 1)
        _ -> i
    Ref.write (skip 0) env.cursor
    Ref.write 0.0 env.loopOffset
    Ref.write true env.playing
    buildTrackMonitor env song
    schedule env
    t <- D.setInterval scheduleIntervalMs (schedule env)
    Ref.write t env.timer
    btn <- D.qs "#btnPlay"
    D.setClass btn "active" true

-- | 再生を止める。タイマーを止め、鳴っている曲のボイスをリリースへ、画面の鳴っている音の表示も消す。
-- | 鍵盤・パッドで弾いている音 (seqVoices 以降のボイス) は止めない
stop :: Env -> Effect Unit
stop env = do
  clearIntervalRef env.timer
  pl <- Ref.read env.playing
  when pl $ Au.postStop (A.range 0 (seqVoices - 1))
  Ref.write false env.playing
  Ref.write [] env.uiQueue
  Ref.write Map.empty env.polyState
  tv <- Ref.read env.tracks
  for_ tv \t -> Ref.modify_ (_ { label = Nothing, midi = Nothing, notes = Map.empty }) t.st
  btn <- D.qs "#btnPlay"
  D.setClass btn "active" false
  where
  clearIntervalRef r = do
    t <- Ref.read r
    when (t /= 0) $ D.clearInterval t
    Ref.write 0 r

-- | 先読みしたイベントを集める (純粋な計算): 進んだ位置と送るイベント
type SchedOut = { cursor :: Int, loopOffset :: Number, batch :: Array { t :: Number, ev :: Mml.Event } }

-- | 先読み。cursor 番目以降のイベントのうち、時刻 (start + loopOffset + イベント時刻) が horizon までのものを集める。
-- | ループのときは曲の最後まで来たら先頭に戻り、loopOffset を曲の長さぶん進める。
-- | 副作用のない計算なので、ワークレットへ送る前に単体で確かめやすい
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

-- | 同時発音数の制限。メロディの音が lim 個を超えて鳴りそうなとき、一番古く鳴り始めた音を先に消音して、新しい音を鳴らす
-- | (ドラムは対象外)。state は鳴っている音の記録で、先読みのたびに引き継ぐ。
-- | 奪われた音の本来の消音は送らない (同じボイスの次の音を消してしまうため)。
-- | 画面の表示 (パートの状態・鍵盤・ピアノロール) は元のイベントを使うので、制限の影響を受けない
limitVoices
  :: Int
  -> Map.Map Int PolyNote
  -> Array { t :: Number, ev :: Mml.Event }
  -> { state :: Map.Map Int PolyNote, out :: Array { t :: Number, ev :: Mml.Event } }
limitVoices lim st0 batch = A.foldl step { state: st0, out: [] } batch
  where
  lim' = max 1 lim
  step acc b
    | b.ev.drum >= 0 = acc { out = A.snoc acc.out b }
    | b.ev.on =
        let
          st1 = Map.delete b.ev.v acc.state
          cut r = case oldest r.state of
            Just { v, note } | countLive r.state >= lim' ->
              cut { state: Map.insert v (note { muted = true }) r.state, out: A.snoc r.out { t: b.t, ev: b.ev { on = false, v = v, drum = -1 } } }
            _ -> r
          r2 = cut { state: st1, out: acc.out }
        in
          { state: Map.insert b.ev.v { start: b.t, muted: false } r2.state, out: A.snoc r2.out b }
    | otherwise = case Map.lookup b.ev.v acc.state of
        Just n | n.muted -> acc { state = Map.delete b.ev.v acc.state }
        _ -> { state: Map.delete b.ev.v acc.state, out: A.snoc acc.out b }
  countLive m = A.length (A.filter (\n -> not n.muted) (A.fromFoldable (Map.values m)))
  oldest m = A.foldl (\best (Tuple v n) -> if n.muted then best else case best of
      Just x | x.note.start <= n.start -> best
      _ -> Just { v, note: n }) Nothing (Map.toUnfoldable m :: Array (Tuple Int PolyNote))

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
      loop <- loopOn
      start <- Ref.read env.startTime
      c0 <- Ref.read env.cursor
      lo0 <- Ref.read env.loopOffset
      bank <- Ref.read env.bank
      -- 背景タブではタイマーが間引かれるので多めに
      let out = collect song start (now + (if hidden then hiddenLookAhead else lookAhead)) loop c0 lo0
      Ref.write out.cursor env.cursor
      Ref.write out.loopOffset env.loopOffset
      -- 同時発音数の上限: 上限を超えるボイスの発音だけを送らない (止める命令は常に送る)
      lim <- fromMaybe melodicVoices <<< Int.fromString <$> (D.getValue =<< D.qs "#polyLimit")
      ps <- Ref.read env.polyState
      let limited = limitVoices lim ps out.batch
      Ref.write limited.state env.polyState
      Au.postEvents (limited.out <#> \b -> toEngineEvent bank b.ev (N.round (b.t * sr)))
      unless (A.null out.batch) $ Ref.modify_ (_ <> map (\b -> { time: b.t, ev: b.ev }) out.batch) env.uiQueue
      when (not loop && out.cursor >= A.length song.events && now > start + out.loopOffset + song.duration + endTailSeconds) do
        stop env
        join (Ref.read env.onEnd)
    _ -> pure unit

-- | 「パートの鳴っている状態」の行 (名前・音色・音名・メーター) を曲のパートごとに作る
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

-- | 毎フレーム呼ばれ、画面を更新する。
-- | 1. 鳴る時刻を過ぎたイベントをパートの状態に反映 (音名・メーター・鳴っている音)。
-- | 2. 表示は変わったときだけ書き換える (毎フレーム書くとレイアウト計算が走って重いため)。
-- | 3. 再生位置 (時間表示) とピアノロールを更新
updatePlayerUI :: Env -> Number -> Effect Unit
updatePlayerUI env now = do
  updateTrackRows env now
  updatePosition env now

-- | 鳴った時刻を過ぎたイベントを反映して、トラックの表示 (音色・音名・音量の棒) を更新する。毎フレーム呼ばれる。
-- |
-- | 音は先読みして早めに音源へ送るので、同じイベントを uiQueue にも入れておき、実際に鳴る時刻になってから画面に出す。
-- | 流れは「applyEvent で状態に反映 → refreshRow で画面に出す値を計算 → 前と違う値だけを画面に書く」。
-- | 前の 2 つは画面に触らない純粋な計算で、画面を書き換えるのはこの関数だけにしている
updateTrackRows :: Env -> Number -> Effect Unit
updateTrackRows env now = do
  queue <- Ref.read env.uiQueue
  rows <- Ref.read env.tracks
  -- uiQueue は時刻順なので、先頭から now までが今回反映する分 (due)、残り (rest) は次のフレーム以降の分
  let { init: due, rest } = A.span (\x -> x.time <= now) queue
  unless (A.null due) do
    Ref.write rest env.uiQueue
    foreachE due \{ ev } -> for_ (A.find (\t -> t.name == ev.track) rows) \t -> Ref.modify_ (applyEvent ev) t.st
  bank <- Ref.read env.bank
  foreachE rows \t -> do
    old <- Ref.read t.st
    let new = refreshRow bank t.rhythm old
    -- 表示は変わったときだけ書き換える (毎フレーム書くとスタイルとレイアウトの計算が起きる)
    when (new.ptext /= old.ptext) $ D.setText t.elPatch new.ptext
    when (new.iconKey /= old.iconKey) $ D.setHTML t.elIcon (if new.iconKey == "" then "" else Icons.svg new.iconKey 18)
    when (new.ntext /= old.ntext) $ D.setText t.elNote new.ntext
    when (new.meter /= old.meter) $ D.setStyle t.elMeter "width" (show new.meter <> "%")
    Ref.write new t.st

-- | 鳴った・止まったイベントを、パートの状態 (鳴っている音・音色・音の大きさ・音名) に反映する。
-- |
-- | ドラム (drum が 0 以上) は打った瞬間だけを扱う。止めるイベントは無視し、表示はメーターが下がりきったときに消える (refreshRow)。
-- | メロディは、どのボイスがどの音を鳴らしているか (notes) を覚え、変わるたびに音名を決め直す
applyEvent :: Mml.Event -> TrackState -> TrackState
applyEvent ev st
  | ev.drum >= 0 =
      if ev.on then st { level = ev.gain, label = Just (Mml.drumChar ev.drum), patch = Just (drumFirst + ev.drum) } else st
  | ev.on = nameNotes st { level = ev.gain, notes = Map.insert ev.v ev.note st.notes, patch = Just ev.patch }
  -- 同じボイスがもう次の音を鳴らしているときは、前の音の消音では消さない
  | Map.lookup ev.v st.notes == Just ev.note = nameNotes st { notes = Map.delete ev.v st.notes }
  | otherwise = nameNotes st

-- | 鳴っている音から、画面に出す音名を決める (一番低い音の名前。和音なら残りの数を添える)
nameNotes :: TrackState -> TrackState
nameNotes st = case A.head notes of
  Nothing -> st { midi = Nothing, label = Nothing }
  Just lowest -> st { midi = Just lowest, label = Just (noteName lowest <> (if others > 0 then "+" <> show others else "")) }
  where
  notes = A.sort (A.fromFoldable (Map.values st.notes))
  others = A.length notes - 1

-- | 1 フレーム進める。メーターを下げ (鳴らしている間のメロディは下げない)、画面に出す文字とメーターの値を決め直す。
-- |
-- | iconKey・ptext・ntext・meter は「画面に出す値」で、状態に入れて次のフレームまで覚えておく。
-- | updateTrackRows が前の値と比べ、変わったものだけを書き換えるために使う。
-- | meter は棒の長さ (0〜100 の整数の %)。整数に丸めるので、わずかな変化では書き換えが起きない
refreshRow :: Array Patch -> Boolean -> TrackState -> TrackState
refreshRow bank rhythm st = st { level = level, iconKey = maybe "" Icons.keyOfPatch st.patch, ptext = maybe "" patchText st.patch, ntext = ntext, meter = meter }
  where
  -- ドラムは打つたびに跳ね上がって速く消え、メロディは音を離してからゆっくり消える
  level
    | rhythm = st.level * drumMeterDecay
    | isNothing st.midi = st.level * meterDecay
    | otherwise = st.level
  patchText id
    | isDrum id = Txt.player.drumPatch { name: maybe "" _.name (A.index bank id) }
    | otherwise = "@" <> show id <> " " <> maybe "?" _.name (A.index bank id)
  -- ドラムの名前は、音が消えたら消す
  ntext = case st.label of
    Just l | not (rhythm && level < meterSilence) -> l
    _ -> "-"
  meter = truncI (N.round (clampN 0.0 1.0 level * 100.0))

-- | 再生位置の時刻と、鍵盤の上に落ちる棒を更新する
updatePosition :: Env -> Number -> Effect Unit
updatePosition env now = do
  ms <- Ref.read env.song
  case ms of
    Nothing -> pure unit
    Just song -> do
      pl <- Ref.read env.playing
      start <- Ref.read env.startTime
      loop <- loopOn
      let
        e0 = if pl then max 0.0 (now - start) else 0.0
        e1 = if loop && song.duration > 0.0 then fmodN e0 song.duration else e0
        el = min e1 song.duration
      pos <- D.qs "#position"
      D.setText pos (fmtTime el <> " / " <> fmtTime song.duration)
      drawRoll kbdLow kbdHigh el rollSeconds loop song.duration

-- | 小数の余り (a mod b)。ループ再生の位置を曲の長さの中に戻すのに使う
fmodN :: Number -> Number -> Number
fmodN a b = a - b * N.trunc (a / b)

-- | 秒 → "m:ss.s" 形式の文字列
fmtTime :: Number -> String
fmtTime t =
  let
    s = toFixed 1 (fmodN t 60.0)
  in
    show (Int.floor (t / 60.0)) <> ":" <> padStart 4 s
  where
  padStart n s = if S.length s >= n then s else padStart n ("0" <> s)

-- | ファイル名に使えない文字を取り除く
safeName :: String -> String
safeName s = S.trim (Re.replace (Re.unsafeRegex "[\\\\/:*?\"<>|「」]" Re.global) "" s)

-- | 曲を WAV ファイルにして保存する。音声エンジンを画面とは別にオフラインで回すので、同時発音数の上限は使わず全音を書き出す
exportWav :: Env -> Effect Unit
exportWav env = do
  song <- compileSong env
  showErrors song.errors
  if A.null song.events then showErrors (song.errors <> [ Txt.player.noNotes ])
  else do
    btn <- D.qs "#btnWav"
    label <- D.textOf btn
    D.setDisabled btn true
    D.setText btn Txt.player.wavExporting
    bank <- Ref.read env.bank
    g <- masterGain
    sel <- D.qs "#songSelect"
    txt <- D.selectedText sel
    let
      base = safeName (if txt == "" then "song" else txt)
      done = do
        D.setDisabled btn false
        D.setText btn label
    Au.renderWav bank (song.events <#> \e -> toEngineEvent bank e e.time) song.duration g
      (\blob -> do
        D.downloadBlobImpl ((if base == "" then "fm-song" else base) <> ".wav") blob
        done)
      (\msg -> do
        showErrors [ Txt.player.wavFailed { error: msg } ]
        done)
