-- | アプリ本体の組み立て: 曲の一覧・読み込み・自動保存・ファイル・再生の結び付けと、楽譜エディタ向けの窓口。
-- | 音色エディタの操作は App.PatchEditor、鍵盤まわりは App.Keyboard、再生の中身は App.Player にある
module App (init) where

import Prelude

import App.Bank (preset, songKey)
import App.Env (Env, HeldKey(..), getPatch, newEnv, showErrors)
import App.Keyboard (setupKeyboard, updateKeyboardUI, voiceOff, voiceOn)
import App.PatchEditor (initPatchPicker, setupPatchEditor)
import App.Player (ensureAudio, exportWav, fmodN, fmtTime, masterGain, play, safeName, stop, updateAudioBadge, updatePlayerUI)
import App.Visuals (Scope, drawScope, newScope)
import App.SongPicker as SP
import Audio as Au
import Data.Array as A
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (toMaybe)
import Data.String as S
import Data.String.Regex (replace, test) as Re
import Data.String.Regex.Flags (global, ignoreCase, noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Effect (Effect, foreachE)
import Effect.Ref as Ref
import Midi as Midi
import Mml as Mml
import Presets (Patch, drumFirst, presetBank)
import Score.Model as SM
import Songs (sampleSongs)
import Songs.Readings (composerOf, readingOf)
import Util (AppApi, fromCharCodes, jsonStringify, readSavedSong)
import Web.Dom as D

-- | 画面の更新ループ (requestAnimationFrame で毎フレーム呼ばれる)。
-- | 再生状態・鍵盤・オシロスコープを更新して、次のフレームを予約する
frame :: Env -> Scope -> Effect Unit
frame env sc = do
  now <- Au.currentTime
  updatePlayerUI env now
  updateKeyboardUI env
  drawScope sc
  D.requestAnimationFrame \_ -> frame env sc

-- | 編集中の曲 (MML テキスト) は localStorage に自動保存する
saveSongSoon :: Env -> Effect Unit
saveSongSoon env = do
  D.clearTimeout =<< Ref.read env.saveSongTimer
  t <- D.setTimeout 400 do
    text <- D.getValue =<< D.qs "#mml"
    dirty <- Ref.read env.songDirty
    void $ D.lsSet songKey (jsonStringify { text, dirty })
  Ref.write t env.saveSongTimer

-- | 曲が編集されたと記録する (編集中の印を付け、曲の選択を「編集中」に戻して、自動保存を予約する)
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

-- | 曲を読み込む。sampleSongs の後ろの番号は songs/ のファイルの曲 (選んだときに取得する)
loadSong :: Env -> Ref.Ref (Array SP.LibSong) -> Int -> Effect Unit
loadSong env lib i = do
  Ref.write false env.songDirty
  let n = A.length sampleSongs
  if i < n then do
    for_ (A.index sampleSongs i) \s -> setSongText env s.mml
    saveSongSoon env
  else do
    songs <- Ref.read lib
    for_ (A.index songs (i - n)) \s -> D.fetchText ("songs/" <> s.file)
      (\text -> do
        -- 取得している間に別の曲に変えていたら読み込まない
        sel <- D.getValue =<< D.qs "#songSelect"
        when (sel == show i) do
          setSongText env text
          saveSongSoon env)
      (\err -> showErrors [ "曲を読み込めませんでした (" <> s.file <> "): " <> err <> " ※ファイルを直接開いた場合は読み込めません" ])

-- | MIDI に書き出すときの GM の楽器番号 (拡張音色は近い GM 楽器、ドラム音色は 0)
gmOf :: Array Patch -> Int -> Int
gmOf bank patch
  | patch < 128 = patch
  | otherwise = case A.index bank patch of
      Just p | p.gm >= 0 -> p.gm
      _ -> case A.index presetBank patch of
        Just p | p.gm >= 0 -> p.gm
        _ -> 0

-- | アプリを組み立てる入口。
-- | 状態を作り、各部品 (曲の一覧・再生・音色エディタ・鍵盤・曲選択) に操作を結び付け、保存された曲を復元して、
-- | 画面の更新ループを始める。楽譜エディタから呼ぶ操作を AppApi として返す
init :: Effect AppApi
init = do
  env <- newEnv
  songSel <- D.qs "#songSelect"
  mml <- D.qs "#mml"
  D.addOption songSel "編集中の曲 (自動保存)" "-1"
  initPatchPicker "#scPatch"
  initPatchPicker "#patchSelect"
  pk <- SP.newPicker songSel
  lib <- setupSongList songSel pk
  setupPlaylist env pk
  restoreSong env lib songSel
  setupSongSelect env lib songSel mml
  setupSongFiles env songSel mml
  setupPlayback env mml
  setupPatchEditor env
  setupKeyboard env
  updateAudioBadge
  sc <- newScope
  D.requestAnimationFrame \_ -> frame env sc
  pure (appApi env mml)

-- | 選択欄と曲選択画面に曲の一覧を入れる。内蔵の曲に続けて、songs/index.json の曲 (全曲版) を足す。
-- | 返すのは全曲版の一覧 (読み込めるまで空)
setupSongList :: D.Element -> SP.Picker -> Effect (Ref.Ref (Array SP.LibSong))
setupSongList songSel pk = do
  groups <- Ref.new (Map.empty :: Map.Map String D.Element) -- 選択欄のグループ名 → <optgroup>
  let
    add composer group name reading value = do
      g <- Map.lookup group <$> Ref.read groups >>= case _ of
        Just g -> pure g
        Nothing -> do
          g <- D.addOptGroup songSel group
          Ref.modify_ (Map.insert group g) groups
          pure g
      D.addOption g name value
      SP.addEntry pk composer group name reading value
  forWithIndex_ sampleSongs \i s -> add (composerOf s.name) s.group s.name (readingOf s.name) (show i)
  lib <- Ref.new ([] :: Array SP.LibSong)
  D.fetchText "songs/index.json"
    (\text -> do
      let songs = SP.parseLibrary text
      Ref.write songs lib
      forWithIndex_ songs \k s -> add s.composer s.group s.name s.reading (show (A.length sampleSongs + k)))
    (\_ -> pure unit)
  pure lib

-- | 曲リスト: 読み込んだ曲を再生する予定なら再生し、曲が終わったら次へ進む。◀ ▶ で前後の曲
setupPlaylist :: Env -> SP.Picker -> Effect Unit
setupPlaylist env pk = do
  Ref.modify_ (_ `A.snoc` (do
    go <- SP.takePending pk
    when go (play env 0.0))) env.songLoaded
  Ref.write (SP.advance pk true true 1) env.onEnd
  D.on' "#btnPrev" "click" (Ref.read env.playing >>= \pl -> SP.advance pk false pl (-1))
  D.on' "#btnNext" "click" (Ref.read env.playing >>= \pl -> SP.advance pk false pl 1)

-- | 自動保存した曲があれば戻し、なければ最初の内蔵曲を読み込む
restoreSong :: Env -> Ref.Ref (Array SP.LibSong) -> D.Element -> Effect Unit
restoreSong env lib songSel = do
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
    loadSong env lib 0

-- | 曲の選択 (編集中の曲を捨てるときは確認する) と、MML 欄の編集
setupSongSelect :: Env -> Ref.Ref (Array SP.LibSong) -> D.Element -> D.Element -> Effect Unit
setupSongSelect env lib songSel mml = do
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
        loadSong env lib i
  D.on mml "input" \_ -> do
    Ref.write "-1" env.lastSel
    markEdited env

-- | MML / MIDI ファイルの保存と読み込み
setupSongFiles :: Env -> D.Element -> D.Element -> Effect Unit
setupSongFiles env songSel mml = do
  -- 保存するファイルの名前 (曲を選んでいればその曲名、そうでなければ song)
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
      when ok $ D.readFileBytes f (openFile env (D.fileName f))

-- | 読み込んだファイルを MML 欄に入れる。MIDI は楽譜モデルを経て MML に変換する
openFile :: Env -> String -> Array Int -> Effect Unit
openFile env name bytes =
  if isMidi then case Midi.toScore bytes { maxParts: 32, keepLeadingRest: false } of
    Left err -> showErrors [ "MIDI ファイルを読み込めませんでした: " <> err ]
    Right { score, warnings } -> do
      let title = Re.replace (Re.unsafeRegex "\\.[^.]+$" Re.noFlags) "" name
      setSongText env (SM.exportMML score (title <> " (MIDI ファイルから変換)"))
      unless (A.null warnings) $ showErrors (map ("MIDI 読み込み: " <> _) warnings)
      edited
  else do
    setSongText env (D.decodeUtf8 bytes)
    edited
  where
  sig = fromCharCodes (A.take 4 bytes)
  isMidi = Re.test (Re.unsafeRegex "\\.(mid|midi|rmi|smf)$" Re.ignoreCase) name || sig == "MThd" || sig == "RIFF"
  edited = do
    Ref.write "-1" env.lastSel
    markEdited env

-- | 再生・停止・WAV 書き出し・音量のボタン、MML 欄のキー操作、同時発音数の上限
setupPlayback :: Env -> D.Element -> Effect Unit
setupPlayback env mml = do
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
  -- 同時発音数の上限は localStorage に覚える
  polySel <- D.qs "#polyLimit"
  savedPoly <- D.lsGet "fmPolyLimit"
  for_ (toMaybe savedPoly) \v -> D.setValue polySel v
  D.on polySel "change" \_ -> void (D.lsSet "fmPolyLimit" =<< D.getValue polySel)

-- ------------------------------------------------------------------ 楽譜エディタ向けの窓口

-- | 楽譜エディタに渡す操作
appApi :: Env -> D.Element -> AppApi
appApi env mml =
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
  , songTime: songTime env
  , previewNote: \patch note ms pan -> when (note >= 0 && note <= 127) do
      p <- getPatch env patch
      preview env ms (if isJust p then patch else 0) note pan
  , previewDrum: \d ms -> do
      let id = drumFirst + d
      p <- fromMaybe (preset id) <$> getPatch env id
      preview env ms id p.note p.pan
  , patchName: \i -> maybe "?" _.name <$> getPatch env i
  , onSongLoaded: \f -> Ref.modify_ (_ `A.snoc` f) env.songLoaded
  }

-- | 再生中なら曲の中の位置 (秒、ループ分は折り返す)
songTime :: Env -> Effect (Maybe Number)
songTime env = do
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

-- | 試聴: ms ミリ秒だけ鳴らす
preview :: Env -> Int -> Int -> Int -> Int -> Effect Unit
preview env ms patch note pan = do
  k <- Ref.modify (_ + 1) env.previewSeq
  voiceOn env (KPreview k) patch note pan
  void $ D.setTimeout ms (voiceOff env (KPreview k))
