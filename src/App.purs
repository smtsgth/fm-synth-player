-- | アプリ本体: 画面、MML シーケンサ、音色エディタ、鍵盤・ドラムパッド、保存
module App (init) where

import Prelude

import App.Bank (bankFrom, isDrum, jsBank, migrateOld, preset, readBank, songKey)
import App.Env (Env, HeldKey(..), curPatchOf, getPatch, modifyCur, newEnv, saveBank, showErrors)
import App.Keyboard (buildDrumPads, buildKeyboard, setOctave, setupKeyHintMode, setupPcKeys, updateKeyboardUI, voiceOff, voiceOn)
import App.PatchEditor (buildEditor, drawPatchVisuals, onPatchEdited, patchLabel, refreshEditor, refreshPatchSelect, selectPatch, syncAllPatches)
import App.Player (ensureAudio, exportWav, fmodN, fmtTime, masterGain, play, safeName, stop, updateAudioBadge, updatePlayerUI)
import App.Scope (Scope, drawScope, newScope)
import App.PatchPicker (initPartButtons, initPatchPicker)
import App.SongPicker as SP
import Audio as Au
import BankJson as BJ
import Common (AppApi)
import Data.Array as A
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (toMaybe)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (replace, test) as Re
import Data.String.Regex.Flags (global, ignoreCase, noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Data.Tuple (Tuple(..))
import Effect (Effect, foreachE)
import Effect.Ref as Ref
import Midi as Midi
import Mml as Mml
import Presets (Patch, drumFirst, presetBank)
import Score.Model as SM
import Songs (sampleSongs)
import Songs.Readings (composerOf, readingOf)
import Util (fromCharCodes, jsonStringify, readSavedSong)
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
loadSong :: Env -> Ref.Ref (Array BJ.LibSong) -> Int -> Effect Unit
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
-- | 状態を作り、各部品 (鍵盤・パッド・音色エディタ・曲選択・楽譜エディタ・再生ボタンなど) に操作を結び付け、
-- | 保存された曲・音色を復元して、画面の更新ループを始める。外から呼ぶ操作を AppApi として返す
init :: Effect AppApi
init = do
  env <- newEnv
  songSel <- D.qs "#songSelect"
  mml <- D.qs "#mml"
  D.addOption songSel "編集中の曲 (自動保存)" "-1"
  initPatchPicker "#scPatch"
  initPatchPicker "#patchSelect"
  initPartButtons
  pk <- SP.newPicker songSel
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
    SP.addEntry pk (composerOf s.name) s.group s.name (readingOf s.name) (show i)
  -- songs/index.json にある曲 (全曲版) を一覧に足す
  lib <- Ref.new ([] :: Array BJ.LibSong)
  D.fetchText "songs/index.json"
    (\text -> do
      let songs = BJ.parseLibrary text
      Ref.write songs lib
      forWithIndex_ songs \k s -> do
        gs <- Ref.read groups
        g <- case A.find (\(Tuple n _) -> n == s.group) gs of
          Just (Tuple _ g) -> pure g
          Nothing -> do
            g <- D.addOptGroup songSel s.group
            Ref.modify_ (_ `A.snoc` Tuple s.group g) groups
            pure g
        D.addOption g s.name (show (A.length sampleSongs + k))
        SP.addEntry pk s.composer s.group s.name s.reading (show (A.length sampleSongs + k)))
    (\_ -> pure unit)
  -- 曲リスト: 読み込んだ曲を再生する予定なら再生し、曲が終わったら次へ進む
  Ref.modify_ (_ `A.snoc` (do
    go <- SP.takePending pk
    when go (play env 0.0))) env.songLoaded
  Ref.write (SP.advance pk true true 1) env.onEnd
  D.on' "#btnPrev" "click" (Ref.read env.playing >>= \pl -> SP.advance pk false pl (-1))
  D.on' "#btnNext" "click" (Ref.read env.playing >>= \pl -> SP.advance pk false pl 1)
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
    D.downloadText "fm-bank.json" (BJ.stringifyBank true (jsBank b)) "application/json"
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
  setupKeyHintMode env
  -- 同時発音数の上限は localStorage に覚える
  polySel <- D.qs "#polyLimit"
  savedPoly <- D.lsGet "fmPolyLimit"
  for_ (toMaybe savedPoly) \v -> D.setValue polySel v
  D.on polySel "change" \_ -> void (D.lsSet "fmPolyLimit" =<< D.getValue polySel)
  setOctave env =<< Ref.read env.kbdOctave
  D.on' "#octDown" "click" (setOctave env <<< (_ - 1) =<< Ref.read env.kbdOctave)
  D.on' "#octUp" "click" (setOctave env <<< (_ + 1) =<< Ref.read env.kbdOctave)
  D.onWindow "resize" \_ -> drawPatchVisuals env
  updateAudioBadge
  sc <- newScope
  D.requestAnimationFrame \_ -> frame env sc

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
