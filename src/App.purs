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
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.String as S
import Data.String.Regex (replace, test) as Re
import Data.String.Regex.Flags (global, ignoreCase, noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Effect (Effect, foreachE)
import Effect.Ref as Ref
import Midi as Midi
import Mml as Mml
import Presets (Patch, drumFirst, extFirst, maxNote, presetBank)
import Score.Model as SM
import SoundFont as SF
import Songs (sampleSongs)
import UiText as Txt
import Util (AppApi, fromCharCodes, jsonStringify, readSavedSong)
import Web.Dom as D

-- | 曲の選択欄で「編集中の曲」を表す値 (曲の番号は 0 から)
editingValue :: String
editingValue = "-1"

-- | 編集中の曲を自動保存するまでの、入力が止まってからの時間 (ミリ秒)
autoSaveDelayMs :: Int
autoSaveDelayMs = 400

-- | 同時発音数の上限を保存する localStorage のキー
polyLimitKey :: String
polyLimitKey = "fmPolyLimit"

-- | 画面の更新ループ (requestAnimationFrame で毎フレーム呼ばれる)。
-- | 再生状態・鍵盤・オシロスコープを更新して、次のフレームを予約する
frame :: Env -> Scope -> Effect Unit
frame env sc = do
  now <- Au.currentTime
  updatePlayerUI env now
  updateKeyboardUI env
  drawScope sc
  D.requestAnimationFrame \_ -> frame env sc

-- | 編集中の曲 (MML テキスト) は localStorage に自動保存する。
-- | 入力中に何度も書かないように、autoSaveDelayMs のあいだ次の呼び出しがなければ書く
saveSongSoon :: Env -> Effect Unit
saveSongSoon env = do
  D.clearTimeout =<< Ref.read env.saveSongTimer
  t <- D.setTimeout autoSaveDelayMs do
    text <- D.getValue =<< D.qs "#mml"
    dirty <- Ref.read env.songDirty
    void $ D.lsSet songKey (jsonStringify { text, dirty })
  Ref.write t env.saveSongTimer

-- | 曲が編集されたと記録する (編集中の印を付け、曲の選択を「編集中」に戻して、自動保存を予約する)
markEdited :: Env -> Effect Unit
markEdited env = do
  Ref.write true env.songDirty
  sel <- D.qs "#songSelect"
  before <- D.getValue sel
  D.setValue sel editingValue
  when (before /= editingValue) (D.dispatch sel "edited") -- 曲リスト一覧の「選んでいる曲」の印を消す
  saveSongSoon env

-- | MML を差し替えて楽譜エディタなどへ知らせる。
-- | 再生を止め、エラー表示を消し、曲の長さの表示を更新してから、songLoaded に登録された処理
-- | (曲リストの続き再生、楽譜エディタの読み込み直し) を呼ぶ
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

-- | 曲を読み込む。sampleSongs の後ろの番号は songs/ のファイルの曲 (選んだときに取得する)。
-- | lib は songs/ の曲の一覧 (setupSongList が読み込む)。読み込んだ曲は「編集していない」状態になる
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
      (\err -> showErrors [ Txt.app.libraryLoadFailed { file: s.file, error: err } ])

-- | MIDI に書き出すときの GM の楽器番号 (拡張音色は近い GM 楽器、ドラム音色は 0)
gmOf :: Array Patch -> Int -> Int
gmOf bank patch
  | patch < extFirst = patch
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
  env <- newEnv -- 状態 (保存した音色バンクもここで読み込む)
  songSel <- D.qs "#songSelect"
  mml <- D.qs "#mml"
  D.addOption songSel Txt.app.editingSong editingValue
  -- 音色の選択欄 (楽譜エディタと音色エディタ) を、押すとダイアログが開くようにする
  initPatchPicker "#scPatch"
  initPatchPicker "#patchSelect"
  -- 曲: 一覧・曲選択画面・曲リスト → 保存した曲の復元 → 選び直し・ファイル・再生
  pk <- SP.newPicker songSel
  lib <- setupSongList songSel pk
  setupPlaylist env pk
  restoreSong env lib songSel
  setupSongSelect env lib songSel mml
  setupSongFiles env songSel mml
  setupPlayback env mml
  -- 音色エディタと鍵盤
  setupPatchEditor env
  setupKeyboard env
  -- 画面の更新ループ
  updateAudioBadge
  sc <- newScope
  D.requestAnimationFrame \_ -> frame env sc
  pure (appApi env mml)

-- | 選択欄と曲選択画面に曲の一覧を入れる。内蔵の曲に続けて、songs/index.json の曲 (全曲版) を足す。
-- | 返すのは全曲版の一覧 (読み込めるまで空)。
-- | 曲の番号 (選択欄の値) は内蔵の曲が 0 から、全曲版はその続き (loadSong はこの番号で見分ける)
setupSongList :: D.Element -> SP.Picker -> Effect (Ref.Ref (Array SP.LibSong))
setupSongList songSel pk = do
  groups <- Ref.new (Map.empty :: Map.Map String D.Element) -- 選択欄のグループ名 → <optgroup>
  let
    -- 1 曲を選択欄と曲選択画面の両方に足す。<optgroup> はグループ名ごとに 1 つ作る
    add composer group name reading value = do
      g <- Map.lookup group <$> Ref.read groups >>= case _ of
        Just g -> pure g
        Nothing -> do
          g <- D.addOptGroup songSel group
          Ref.modify_ (Map.insert group g) groups
          pure g
      D.addOption g name value
      SP.addEntry pk composer group name reading value
  forWithIndex_ sampleSongs \i s -> add s.composer s.group s.name s.reading (show i)
  SP.renderLists pk
  lib <- Ref.new ([] :: Array SP.LibSong)
  D.fetchText "songs/index.json"
    (\text -> do
      let songs = SP.parseLibrary text
      Ref.write songs lib
      forWithIndex_ songs \k s -> add s.composer s.group s.name s.reading (show (A.length sampleSongs + k))
      SP.renderLists pk)
    (\_ -> pure unit)
  pure lib

-- | 曲リスト: 読み込んだ曲を再生する予定なら再生し、曲が終わったら次へ進む。◀ ▶ で前後の曲。
-- | 曲の読み込みは取得を待つことがあるので、再生は「読み込んだあと」の処理 (songLoaded) に登録する
setupPlaylist :: Env -> SP.Picker -> Effect Unit
setupPlaylist env pk = do
  Ref.modify_ (_ `A.snoc` (do
    go <- SP.takePending pk
    when go (play env 0.0)
    SP.renderLists pk)) env.songLoaded
  Ref.write (SP.advance pk true true 1) env.onEnd
  D.on' "#btnPrev" "click" (Ref.read env.playing >>= \pl -> SP.advance pk false pl (-1))
  D.on' "#btnNext" "click" (Ref.read env.playing >>= \pl -> SP.advance pk false pl 1)

-- | 自動保存した曲があれば戻し、なければ最初の内蔵曲を読み込む。
-- | 保存した内容が内蔵の曲と同じで、編集していなければ、その曲を選んだ状態にする
restoreSong :: Env -> Ref.Ref (Array SP.LibSong) -> D.Element -> Effect Unit
restoreSong env lib songSel = do
  saved <- readSavedSong <<< fromMaybe "null" <<< toMaybe <$> D.lsGet songKey
  if saved.ok && S.trim saved.text /= "" then do
    Ref.write saved.dirty env.songDirty
    let
      idx = A.findIndex (\s -> s.mml == saved.text) sampleSongs
      ls = case idx of
        Just i | not saved.dirty -> show i
        _ -> editingValue
    Ref.write ls env.lastSel
    D.setValue songSel ls
    setSongText env saved.text
  else do
    D.setValue songSel "0"
    loadSong env lib 0

-- | 曲の選択 (編集中の曲を捨てるときは確認する) と、MML 欄の編集。
-- | env.lastSel は直前の選択。「編集中の曲」を選んだときや、確認でやめたときは、そこへ戻す
setupSongSelect :: Env -> Ref.Ref (Array SP.LibSong) -> D.Element -> D.Element -> Effect Unit
setupSongSelect env lib songSel mml = do
  D.on songSel "change" \_ -> do
    v <- D.getValue songSel
    let i = fromMaybe (-1) (Int.fromString v)
    last <- Ref.read env.lastSel
    if i < 0 then D.setValue songSel last
    else do
      dirty <- Ref.read env.songDirty
      ok <- if dirty then D.confirm Txt.app.confirmDiscardForSample else pure true
      if not ok then D.setValue songSel last
      else do
        Ref.write v env.lastSel
        loadSong env lib i
  D.on mml "input" \_ -> do
    Ref.write editingValue env.lastSel
    markEdited env

-- | MML / MIDI ファイルの保存と読み込み。MML は改行を CRLF にそろえて保存し、
-- | MIDI に書き出すときに MML のエラーがあれば画面に出す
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
    D.setValue fileMml "" -- 同じファイルをもう一度選べるようにする
    for_ (A.head files) \f -> do
      dirty <- Ref.read env.songDirty
      ok <- if dirty then D.confirm Txt.app.confirmDiscardForFile else pure true
      when ok $ D.readFileBytes f (openFile env (D.fileName f))

-- | 読み込んだファイルを MML 欄に入れる。MIDI は楽譜モデルを経て MML に変換する。
-- | 拡張子か先頭の 4 バイト (MThd・RIFF) で MIDI と判定し、それ以外は UTF-8 の MML とみなす。
-- | 読み込んだ曲は「編集中の曲」の扱いにする
openFile :: Env -> String -> Array Int -> Effect Unit
openFile env name bytes =
  if isMidi then case Midi.toScore bytes { maxParts: Mml.maxTracks, keepLeadingRest: false } of
    Left err -> showErrors [ Txt.app.midiReadFailed { error: err } ]
    Right { score, warnings } -> do
      let title = Re.replace (Re.unsafeRegex "\\.[^.]+$" Re.noFlags) "" name
      setSongText env (SM.exportMML score (Txt.app.midiConvertedTitle { title }))
      unless (A.null warnings) $ showErrors (map (\message -> Txt.app.midiWarning { message }) warnings)
      edited
  else do
    setSongText env (D.decodeUtf8 bytes)
    edited
  where
  sig = fromCharCodes (A.take 4 bytes)
  isMidi = Re.test (Re.unsafeRegex "\\.(mid|midi|rmi|smf)$" Re.ignoreCase) name || sig == "MThd" || sig == "RIFF"
  edited = do
    Ref.write editingValue env.lastSel
    markEdited env

-- | 使っている音源 ("fm" か "sf") を localStorage に覚えるキー
soundSourceKey :: String
soundSourceKey = "fm.soundSource"

-- | 音源の切り替え (FM 音源 / SoundFont) と、SoundFont ファイルを開く・保存を消す操作。
-- | 開いたファイルはブラウザに保存して、次に開いたときに読み戻す (そのとき使っていた音源も戻す)
setupSoundSource :: Effect Unit
setupSoundSource = do
  select <- D.qs "#soundSource"
  input <- D.qs "#fileSf2"
  sfOption <- D.qs "#sfOption"
  removeButton <- D.qs "#btnSfRemove"
  loaded <- Ref.new Nothing
  let
    use font = do
      -- 再生中なら、鳴っている音を止めてから切り替える (再生は続き、次の音から新しい音源になる)
      Au.setSoundFont font
      D.setValue select (maybe "fm" (const "sf") font)
    remember source = void $ D.lsSet soundSourceKey source
    option label = D.setOptionText select "sf" label
    -- 読めたら一覧に出して k。読めなければ理由を出して、表示を元に戻す
    register name buffer k = SF.parse buffer >>= case _ of
      Left reason -> failed case reason of
        "notSf2" -> Txt.soundFont.notSf2
        "compressed" -> Txt.soundFont.compressed
        _ -> Txt.soundFont.broken
      Right font -> do
        let label = Txt.soundFont.option { name }
        Ref.write (Just { font, label }) loaded
        option label
        D.setDisabled sfOption false
        k font
    failed message = do
      option =<< (Ref.read loaded <#> maybe "SoundFont" _.label)
      showErrors [ Txt.soundFont.failed { error: message } ]
  D.on select "change" \_ -> do
    v <- D.getValue select
    remember v
    use =<< if v == "sf" then map _.font <$> Ref.read loaded else pure Nothing
  D.on input "change" \e -> do
    let files = D.evFiles e
    D.setValue input ""
    for_ (A.head files) \file -> do
      option Txt.soundFont.loading
      SF.readBuffer file
        ( \buffer -> register (D.fileName file) buffer \font -> do
            showErrors []
            use (Just font)
            remember "sf"
            SF.storeSaved (D.fileName file) buffer (D.setHidden removeButton false)
              (\message -> showErrors [ Txt.soundFont.saveFailed { error: message } ])
        )
        failed
  D.on removeButton "click" \_ -> do
    ok <- D.confirm Txt.soundFont.removeConfirm
    when ok do
      SF.removeSaved
        ( do
            Ref.write Nothing loaded
            use Nothing
            remember "fm"
            option "SoundFont"
            D.setDisabled sfOption true
            D.setHidden removeButton true
        )
        (\message -> showErrors [ Txt.soundFont.removeFailed { error: message } ])
  -- 前に保存した SoundFont を読み戻す (読み終わる前に別のファイルを開いていたら、そちらを優先する)
  SF.loadSaved \name buffer -> do
    D.setHidden removeButton false
    current <- Ref.read loaded
    when (isNothing current) do
      register name buffer \font -> do
        source <- toMaybe <$> D.lsGet soundSourceKey
        when (source == Just "sf") $ use (Just font)

-- | 再生・停止・WAV 書き出し・音量のボタン、MML 欄のキー操作 (Ctrl+Enter 再生、Esc 停止、Tab 入力)、
-- | 全消音 (停止して、押している鍵の記録も消す)、同時発音数の上限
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
  setupSoundSource
  D.on' "#audioState" "click" (ensureAudio env (pure unit))
  D.on' "#btnPanic" "click" do
    stop env
    Ref.write Map.empty env.held
    Ref.write Map.empty env.pcHeld
    Au.postPanic
  -- 同時発音数の上限は localStorage に覚える
  polySel <- D.qs "#polyLimit"
  savedPoly <- D.lsGet polyLimitKey
  for_ (toMaybe savedPoly) \v -> D.setValue polySel v
  D.on polySel "change" \_ -> void (D.lsSet polyLimitKey =<< D.getValue polySel)

-- ------------------------------------------------------------------ 楽譜エディタ向けの窓口

-- | 楽譜エディタに渡す操作 (Util.AppApi)。楽譜エディタはこれを通して、本体の MML の読み書き・再生・
-- | 試聴・音色名を使う
appApi :: Env -> D.Element -> AppApi
appApi env mml =
  { getMML: D.getValue mml
  , setMML: \text -> do
      cur <- D.getValue mml
      -- 中身が変わるときだけ書き換える (同じなら再生も止めない)
      when (cur /= text) do
        pl <- Ref.read env.playing
        when pl $ stop env
        D.setValue mml text
        markEdited env
  , play: play env
  , stop: stop env
  , isPlaying: Ref.read env.playing
  , songTime: songTime env
  -- 音色が無ければ @0 で鳴らす
  , previewNote: \patch note ms pan -> when (note >= 0 && note <= maxNote) do
      p <- getPatch env patch
      preview env ms (if isJust p then patch else 0) note pan
  -- ドラム d は、そのドラム音色の音程と定位で鳴らす
  , previewDrum: \d ms -> do
      let id = drumFirst + d
      p <- fromMaybe (preset id) <$> getPatch env id
      preview env ms id p.note p.pan
  , patchName: \i -> maybe "?" _.name <$> getPatch env i
  , onSongLoaded: \f -> Ref.modify_ (_ `A.snoc` f) env.songLoaded
  }

-- | 再生中なら曲の中の位置 (秒、ループ分は折り返す)。
-- | 再生していないときと、まだ鳴り始める時刻の前は Nothing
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

-- | 試聴: ms ミリ秒だけ鳴らす。鍵盤と同じボイスを使う。
-- | 呼ぶたびに別の番号 (KPreview) にするので、続けて呼んでも、前の音の消音は後の音に影響しない
preview :: Env -> Int -> Int -> Int -> Int -> Effect Unit
preview env ms patch note pan = do
  k <- Ref.modify (_ + 1) env.previewSeq
  voiceOn env (KPreview k) patch note pan
  void $ D.setTimeout ms (voiceOff env (KPreview k))
