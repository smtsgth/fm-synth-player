-- | 楽譜エディタ: 五線譜の描画 (canvas)、ミニマップ、マウス・タッチ・キーボードによる編集、パネル
-- |
-- | 楽譜を編集すると MML を生成し直して MML 欄へ書き戻す (AppApi.setMML)。
-- | 音符は id で見分ける (選択は id の集合)。
-- |
-- | 下のモジュールに分かれている (上のものほど下位で、下位は上位を参照しない)
-- |   Score.Editor.Base    状態・定数・座標の計算・記号用フォント
-- |   Score.Editor.Draw    五線譜・音符・ミニマップの描画
-- |   Score.Editor.Edit    編集操作・元に戻す・MML への書き出し・ステータス行やパート一覧の表示
-- |   Score.Editor.Input   マウス・タッチ・キーボード・再生位置の追従
-- |   Score.Editor         パネル (ツールバー・パート一覧・設定・移調) の組み立て、MML 欄との同期と初期化 (このモジュール)
module Score.Editor (init) where

import Prelude

import Data.Array as A
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.Set as Set
import Data.String as S
import Data.String.CodeUnits as SCU
import Effect (Effect, forE)
import Effect.Ref as Ref
import Icons as Icons
import Mml as Mml
import Presets (extFirst, familySize)
import Score.Editor.Base (Env, barTicks, curPart, eighth, findLast, getView, loadGlyphFont, melodicCount, modifyPart)
import Score.Editor.Draw (fitCanvas, render, setupMap, updateSize)
import Score.Editor.Edit (afterLenChange, changed, deleteSelection, posText, pushUndo, redo, selectPart, setBaseLen, setMode, toggleChord, transposeScope, transposeSel, undo, updateStatus)
import Score.Editor.Input (lastPitchBefore, onKeyDown, onPointerDown, onPointerMove, onPointerUp, playFrom, restInput, tickLoop)
import Score.Model as SM
import Score.Model (Score)
import Util (AppApi, clampI, clampN, fmtNum, parseNum, toN, truncI)
import Web.Dom as D
import UiText as Txt

-- | MML 欄を手で書き換えてから、楽譜に反映するまで待つ時間 (ミリ秒)
mmlSyncDelayMs :: Int
mmlSyncDelayMs = 700

-- | Ctrl + ホイール 1 回で変える拡大率
wheelZoomStep :: Number
wheelZoomStep = 1.1

-- | パートの名前に使う文字 (R はリズム用なので使わない) と、足りないときに付ける番号の上限
partLetters :: String
partLetters = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"

maxNameRounds :: Int
maxNameRounds = 10

-- | 調の名前の言語を保存する localStorage のキー
keyLangKey :: String
keyLangKey = "fmKeyLang"

-- | 小節数の上限
maxBars :: Int
maxBars = 999

-- | 移調できる半音数の上限 (上下)
maxTranspose :: Int
maxTranspose = 48

-- | 音色を変えたときの試聴の長さ (ミリ秒)
patchPreviewMs :: Int
patchPreviewMs = 400

-- ================================================================== MML 欄との同期
loadFromMML :: Env -> String -> Boolean -> Effect Unit
loadFromMML env text keepView = do
  let s = (SM.importMML text).score
  Ref.modify_ (max (SM.maxId s + 1)) env.nextId
  Ref.modify_ (\st -> st { score = s, cur = if keepView then clampI 0 (A.length s.parts - 1) st.cur else 0, sel = Set.empty, cursor = if keepView then st.cursor else 0.0 }) env.st
  unless keepView do
    Ref.write [] env.undoStack
    Ref.write [] env.redoStack
    D.setScrollLeft env.scroller 0.0
    D.setScrollTop env.scroller 0.0
  Ref.write text env.lastExported
  changed env true
  updateStatus env


-- | 楽譜エディタを組み立てる入口。
-- | キャンバス・状態 (楽譜・選択・カーソル・モード・入力の音長)・元に戻す履歴・クリップボードなどを作り、
-- | パネル・キー・マウス操作・スクロールを結び付ける。api は本体アプリとのやりとり (MML の読み書き、試聴、再生位置など)
init :: AppApi -> Effect Unit
init api = do
  env <- newEnv api
  setupPanel env
  setupMap env "#scHMap" "h"
  setupMap env "#scVMap" "v"
  bindCanvas env
  bindMML env
  loadGlyphFont (Ref.write true env.mapDirty *> render env)
  fitCanvas env
  D.requestAnimationFrame \_ -> tickLoop env
  -- テスト用
  D.setScoreGlobal (_.score <$> Ref.read env.st)

-- | 楽譜エディタの状態 (楽譜・選択・表示の位置や大きさ・マウス操作の途中の値など) を作る
newEnv :: AppApi -> Effect Env
newEnv api = do
  canvas <- D.qs "#scCanvas"
  ctx <- D.getContext canvas
  base <- D.newCanvas
  baseCtx <- D.getContext base
  scroller <- D.qs "#scScroll"
  inner <- D.qs "#scInner"
  st <- Ref.new
    { score: SM.emptyScore, cur: 0, cursor: 0.0, sel: Set.empty, mode: "input", baseLen: eighth, dotted: false, triplet: false, chordMode: false }
  undoStack <- Ref.new []
  redoStack <- Ref.new []
  clip <- Ref.new Nothing
  nextId <- Ref.new 1
  exportTimer <- Ref.new 0
  lastExported <- Ref.new ""
  ppt <- Ref.new 1.0
  viewW <- Ref.new 0.0
  viewH <- Ref.new 0.0
  dpr <- Ref.new 1.0
  hover <- Ref.new Nothing
  rubber <- Ref.new Nothing
  playTick <- Ref.new Nothing
  renderQueued <- Ref.new false
  cursorQueued <- Ref.new false
  drag <- Ref.new Nothing
  touches <- Ref.new Map.empty
  touch <- Ref.new Nothing
  maps <- Ref.new []
  mapDirty <- Ref.new true
  pure
    { api, st, undoStack, redoStack, clip, nextId, exportTimer, lastExported, canvas, ctx, base, baseCtx, scroller, inner, ppt, viewW, viewH, dpr
    , hover, rubber, playTick, renderQueued, cursorQueued, drag, touches, touch, maps, mapDirty
    }

-- | キャンバスと、それを入れたスクロール領域の操作を結び付ける
bindCanvas :: Env -> Effect Unit
bindCanvas env = do
  let
    canvas = env.canvas
    scroller = env.scroller
  D.on canvas "pointerdown" (onPointerDown env)
  D.on canvas "pointermove" (onPointerMove env)
  D.on canvas "pointerup" (onPointerUp env)
  D.on canvas "pointercancel" (onPointerUp env)
  D.on canvas "pointerleave" \_ -> do
    hv <- Ref.read env.hover
    dr <- Ref.read env.drag
    when (isJust hv && isNothing dr) do
      Ref.write Nothing env.hover
      render env
  D.on canvas "contextmenu" D.preventDefault
  D.on scroller "scroll" \_ -> render env
  D.on scroller "keydown" (onKeyDown env)
  D.onActive scroller "wheel" \e -> when (D.evCtrl e) do
    D.preventDefault e
    z <- D.qs "#scZoom"
    lo <- D.getMin z
    hi <- D.getMax z
    v <- fromMaybe 1.0 <<< N.fromString <$> D.getValue z
    D.setValue z (fmtNum (clampN lo hi (v * (if D.evDeltaY e < 0.0 then wheelZoomStep else 1.0 / wheelZoomStep))))
    D.dispatch z "input"
  D.observeResize scroller (fitCanvas env)

-- | MML 欄との同期: 最初の読み込みと、曲の読み込み・手での書き換えの反映
bindMML :: Env -> Effect Unit
bindMML env = do
  let api = env.api
  text0 <- api.getMML
  loadFromMML env text0 false
  api.onSongLoaded do
    t <- api.getMML
    loadFromMML env t false
  -- MML 欄を手で書き換えたら楽譜に反映 (少し待ってから)
  mml <- D.qs "#mml"
  timer <- Ref.new 0
  D.on mml "input" \_ -> do
    D.clearTimeout =<< Ref.read timer
    t <- D.setTimeout mmlSyncDelayMs do
      text <- api.getMML
      last <- Ref.read env.lastExported
      unless (text == last) do
        pushUndo env
        loadFromMML env text true
    Ref.write t timer

-- ================================================================== パネル (パート一覧・設定・ツールバー・移調)

-- | パートの音色の選択欄を作る (GM の系統ごとのグループに、"@番号 名前" の項目)
buildPatchSelect :: Env -> Effect Unit
buildPatchSelect env = do
  s <- D.qs "#scPatch"
  D.setHTML s ""
  -- GM の 128 音色ぶんの系統 (拡張音色とドラムは出さない)
  forWithIndex_ (A.take (extFirst / familySize) Txt.names.patchFamilies) \f fam -> do
    g <- D.addOptGroup s fam
    forE (f * familySize) ((f + 1) * familySize) \i -> do
      n <- env.api.patchName i
      D.addOption g ("@" <> show i <> " " <> n) (show i)

-- | パートの追加ボタンにアイコンを付ける
setPartButtonIcons :: Effect Unit
setPartButtonIcons = do
  addP <- D.qs "#scAddPart"
  D.setHTML addP ("＋ <span class=\"patch-icon\">" <> Icons.svg "piano" 18 <> "</span> " <> Txt.score.addPart)
  addD <- D.qs "#scAddDrum"
  D.setHTML addD ("＋ <span class=\"patch-icon\">" <> Icons.svg "kit" 18 <> "</span> " <> Txt.score.addDrum)

-- | まだ使われていない次のパート名 (A〜Z。足りなければ A2〜Z2、…)
nextPartName :: Score -> Maybe String
nextPartName s =
  let
    used = Set.fromFoldable (map _.name s.parts)
    letters = A.filter (_ /= "R") (map (\c -> SCU.slice c (c + 1) partLetters) (A.range 0 (SCU.length partLetters - 1)))
    names = A.concatMap (\k -> map (\l -> if k == 0 then l else l <> show (k + 1)) letters) (A.range 0 (maxNameRounds - 1))
  in
    A.find (\n -> not (Set.member n used)) names

-- | 調の名前 (lang: "ja" 日本語 / "en" 英語 / "de" ドイツ語)。k は ♯ の数 (♭ は負)。長調 / 平行短調
keyNameIn :: String -> Int -> String
keyNameIn lang k = case lang of
  "en" -> pick Txt.names.keysEn
  "de" -> pick Txt.names.keysDe
  _ -> SM.keyName k
  where
  pick names = fromMaybe "" (A.index names (k + SM.maxKeyAccs))

-- | 調号の表示名 (♯/♭ の数と、lang の言語での調の名前)
keyLabel :: String -> Int -> String
keyLabel lang k = (if k > 0 then "♯" <> show k else if k < 0 then "♭" <> show (-k) else "♮") <> "  " <> keyNameIn lang k

-- | 楽譜エディタのツールバーやパネルの部品を作り、操作を結び付ける (部品ごとの関数に分けてある)。
-- | 楽譜を変える操作は、pushUndo で元に戻せるようにしてから env.st を変え、changed env false で
-- | 画面の描き直しと MML への書き戻しをする (第 2 引数は「書き戻さない」の指定)
setupPanel :: Env -> Effect Unit
setupPanel env = do
  buildPatchSelect env
  setPartButtonIcons
  setupEditButtons env
  setupTranspose env (D.focus env.scroller)
  setupKeySelect env
  setupPlayButtons env
  setupSongSettings env
  setupZoom env
  setupPartButtons env
  setupPartFields env

-- | ツールバー: 音長・入力モード・付点・3 連符・休符・和音・削除・半音の上げ下げ (押した後は楽譜へ戻る)
setupEditButtons :: Env -> Effect Unit
setupEditButtons env = do
  let refocus = D.focus env.scroller
  -- 音長と入力モードのボタンは、data-len・data-mode の値を使う
  lens <- D.qsa "#scLens button"
  for_ lens \b -> D.on b "click" \_ -> do
    l <- D.getData b "len"
    setBaseLen env (fromMaybe eighth (N.fromString l))
    refocus
  modes <- D.qsa "#scMode button"
  for_ modes \b -> D.on b "click" \_ -> do
    m <- D.getData b "mode"
    setMode env m
    refocus
  D.on' "#scDot" "click" do
    Ref.modify_ (\st -> st { dotted = not st.dotted }) env.st
    afterLenChange env
    refocus
  D.on' "#scTri" "click" do
    Ref.modify_ (\st -> st { triplet = not st.triplet }) env.st
    afterLenChange env
    refocus
  D.on' "#scRest" "click" (restInput env *> refocus)
  D.on' "#scChord" "click" (toggleChord env *> refocus)
  D.on' "#scDel" "click" (deleteSelection env *> refocus)
  D.on' "#scSemiUp" "click" (transposeSel env 1 *> refocus)
  D.on' "#scSemiDown" "click" (transposeSel env (-1) *> refocus)

-- | 調号の選択欄 (♯ と ♭ はそれぞれ SM.maxKeyAccs 個まで。調の名前の言語は localStorage に覚える)。調号は MML の #key に書かれる
setupKeySelect :: Env -> Effect Unit
setupKeySelect env = do
  ks <- D.qs "#scKey"
  langSel <- D.qs "#scKeyLang"
  saved <- toMaybe <$> D.lsGet keyLangKey
  D.setValue langSel (fromMaybe "ja" saved)
  let
    fillKeys = do
      lang <- D.getValue langSel
      cur <- D.getValue ks
      D.setHTML ks ""
      for_ (A.reverse (A.range (-SM.maxKeyAccs) SM.maxKeyAccs)) \k -> D.addOption ks (keyLabel lang k) (show k)
      D.setValue ks (if cur == "" then "0" else cur)
  fillKeys
  D.on langSel "change" \_ -> do
    lang <- D.getValue langSel
    void (D.lsSet keyLangKey lang)
    fillKeys
  D.on ks "change" \_ -> do
    v <- D.getValue ks
    pushUndo env
    Ref.modify_ (\st -> st { score = st.score { key = Just (fromMaybe 0 (Int.fromString v)) } }) env.st
    changed env false

-- | 元に戻す・やり直し・再生 (カーソル位置から)・最初から再生・停止
setupPlayButtons :: Env -> Effect Unit
setupPlayButtons env = do
  D.on' "#scUndo" "click" (undo env)
  D.on' "#scRedo" "click" (redo env)
  D.on' "#scPlay" "click" (playFrom env =<< _.cursor <$> Ref.read env.st)
  D.on' "#scPlayTop" "click" (playFrom env 0.0)
  D.on' "#scStop" "click" env.api.stop

-- | 曲全体の設定: 拍子・テンポ (曲頭と、カーソル位置からの変更)・小節数
setupSongSettings :: Env -> Effect Unit
setupSongSettings env = do
  meter <- D.qs "#scMeter"
  D.on meter "change" \_ -> do
    v <- D.getValue meter
    case map Int.fromString (S.split (S.Pattern "/") v) of
      [ Just n, Just d ] -> do
        pushUndo env
        -- 小節数を保ったまま拍子を変える
        Ref.modify_ (\st ->
          let
            bars = N.ceil (st.score.endTick / barTicks st.score)
            s1 = st.score { meter = { num: n, den: d } }
          in
            st { score = s1 { endTick = max (barTicks s1 * bars) 1.0 } }) env.st
        changed env false
      _ -> pure unit
  -- 曲頭のテンポ: 時刻 0 の指定があれば書き換え、なければ足す (空欄などは既定の速さ。範囲は Mml.clampBpm)
  tempoEl <- D.qs "#scTempo"
  D.on tempoEl "change" \_ -> do
    s <- D.getValue tempoEl
    let
      v0 = fromMaybe 0.0 (N.fromString (S.trim s))
      v = Mml.clampBpm (if v0 == 0.0 || N.isNaN v0 then Mml.defaultBpm else v0)
    pushUndo env
    Ref.modify_ (\st ->
      let
        ts = st.score.tempos
        ts2 = case A.head ts of
          Just t | t.tick <= 0.0 -> fromMaybe ts (A.modifyAt 0 (_ { bpm = v }) ts)
          _ -> A.cons { tick: 0.0, bpm: v } ts
      in
        st { score = st.score { tempos = ts2 } }) env.st
    changed env false
  D.on' "#scTempoAt" "click" (tempoAtCursor env)
  -- 小節数 (1〜maxBars) を変える = 楽譜の終わりの位置を変える
  barsEl <- D.qs "#scBars"
  D.on barsEl "change" \_ -> do
    s <- D.getValue barsEl
    let
      n0 = maybe 0 (truncI <<< N.round) (N.fromString (S.trim s))
      n = clampI 1 maxBars (if n0 == 0 then 1 else n0)
    pushUndo env
    Ref.modify_ (\st -> st { score = st.score { endTick = toN n * barTicks st.score } }) env.st
    changed env false

-- | カーソル位置からのテンポを尋ねて設定する (空欄なら、その位置のテンポ変更を削除)。
-- | 入力欄には、いまその位置で効いているテンポを入れておく
tempoAtCursor :: Env -> Effect Unit
tempoAtCursor env = do
  st <- Ref.read env.st
  let
    cursor = st.cursor
    ex = A.find (\t -> t.tick == cursor) st.score.tempos
    cur0 = case ex of
      Just t -> t.bpm
      Nothing -> maybe Mml.defaultBpm _.bpm (findLast (\g -> g.tick <= cursor) (SM.tempoSegs st.score.tempos))
  ans <- D.prompt (Txt.score.tempoPrompt { position: posText st.score cursor }) (fmtNum cur0)
  for_ (toMaybe ans) \a -> do
    pushUndo env
    let
      ts1 = A.filter (\t -> t.tick /= cursor || cursor == 0.0) st.score.tempos
      ts2 = case parseNum a of
        Just v | S.trim a /= "" && v > 0.0 ->
          let bpm = Mml.clampBpm v
          in case A.findIndex (\t -> t.tick == cursor) ts1 of
            Just i -> fromMaybe ts1 (A.modifyAt i (_ { bpm = bpm }) ts1)
            Nothing -> A.snoc ts1 { tick: cursor, bpm }
        _ -> ts1
    Ref.write st { score = st.score { tempos = A.sortWith _.tick ts2 } } env.st
    changed env false

-- | 横方向の拡大率 (画面の中央の位置を保つ)
setupZoom :: Env -> Effect Unit
setupZoom env = do
  zoom <- D.qs "#scZoom"
  D.on zoom "input" \_ -> do
    v <- getView env
    z <- fromMaybe 1.0 <<< N.fromString <$> D.getValue zoom
    let center = (v.sl + v.w / 2.0 - v.gutter) / v.ppt
    Ref.write z env.ppt
    updateSize env
    D.setScrollLeft env.scroller (max 0.0 (center * z + v.gutter - v.w / 2.0))
    render env

-- | パートの追加・削除・並べ替え
setupPartButtons :: Env -> Effect Unit
setupPartButtons env = do
  -- メロディのパートは、リズムパートの前に入れる (Mml.maxTracks 個まで)。名前は使っていない次の文字
  D.on' "#scAddPart" "click" do
    st <- Ref.read env.st
    when (melodicCount st.score < Mml.maxTracks) $ for_ (nextPartName st.score) \name -> do
      pushUndo env
      let
        p = SM.newPart name false 0
        ri = A.findIndex _.rhythm st.score.parts
        at' = fromMaybe (A.length st.score.parts) ri
      Ref.write st { score = st.score { parts = fromMaybe st.score.parts (A.insertAt at' p st.score.parts) }, cur = at', sel = Set.empty } env.st
      changed env false
      selectPart env at' false
  -- リズムパート R は 1 つだけ
  D.on' "#scAddDrum" "click" do
    st <- Ref.read env.st
    unless (A.any _.rhythm st.score.parts) do
      pushUndo env
      let parts = A.snoc st.score.parts (SM.newPart "R" true 0)
      Ref.write st { score = st.score { parts = parts }, cur = A.length parts - 1, sel = Set.empty } env.st
      changed env false
  -- 最後の 1 つは消せない。音があるパートは確認する
  D.on' "#scPartDel" "click" do
    st <- Ref.read env.st
    when (A.length st.score.parts > 1) do
      let p = curPart st
      ok <- if A.null p.notes then pure true else D.confirm (Txt.score.deletePartConfirm { name: p.name, count: show (A.length p.notes) })
      when ok do
        pushUndo env
        let parts = fromMaybe st.score.parts (A.deleteAt st.cur st.score.parts)
        Ref.write st { score = st.score { parts = parts }, cur = clampI 0 (A.length parts - 1) st.cur, sel = Set.empty } env.st
        changed env false
  D.on' "#scPartUp" "click" (movePart env (-1))
  D.on' "#scPartDown" "click" (movePart env 1)

-- | 編集中のパートを d だけ上下へ移す
movePart :: Env -> Int -> Effect Unit
movePart env d = do
  st <- Ref.read env.st
  let j = st.cur + d
  when (j >= 0 && j < A.length st.score.parts) do
    pushUndo env
    let
      ps = st.score.parts
      swapped = case { a: A.index ps st.cur, b: A.index ps j } of
        { a: Just a, b: Just b } -> fromMaybe ps (A.updateAt j a ps >>= A.updateAt st.cur b)
        _ -> ps
    Ref.write st { score = st.score { parts = swapped }, cur = j } env.st
    changed env false

-- | パートの設定欄 (音色・音量・定位・ビブラート・ゲート・音部記号)
setupPartFields :: Env -> Effect Unit
setupPartFields env = do
  partField env "#scPatch" "patch" ""
  partField env "#scVol" "vol" "#scVolV"
  partField env "#scPan" "pan" "#scPanV"
  partField env "#scMod" "modDepth" "#scModV"
  partField env "#scQ" "q" "#scQV"
  partField env "#scClef" "clef" ""
  -- 音部記号のボタンは、隠した選択欄の値を変えて、同じ処理を通す
  clefSel <- D.qs "#scClef"
  clefBtns <- D.qsa "#scClefBtns button"
  for_ clefBtns \b -> D.on b "click" \_ -> do
    v <- D.getData b "clef"
    D.setValue clefSel v
    D.dispatch clefSel "input"
    D.dispatch clefSel "change"

-- | 設定欄 1 つ: 値 (key の項目) を編集中のパートに反映する。fmtId は値を表示する要素 (無ければ空)。
-- | 元に戻すための記録は、操作の始め (最初の input) に 1 回だけ取る
partField :: Env -> String -> String -> String -> Effect Unit
partField env id key fmtId = do
  el <- D.qs id
  pushed <- Ref.new false
  D.on el "input" \_ -> do
    st <- Ref.read env.st
    let p = curPart st
    pu <- Ref.read pushed
    unless pu do
      pushUndo env
      Ref.write true pushed
    sv <- D.getValue el
    let
      vn = fromMaybe 0.0 (N.fromString sv)
      vi = truncI vn
      -- 既定値と同じになった個別指定は消す
      p2 = case key of
        "patch" -> p { patch = vi, notes = map (\n -> if n.patch == vi then n { patch = -1 } else n) p.notes }
        "vol" -> p { vol = vi, notes = map (\n -> if n.vol == vi then n { vol = -1 } else n) p.notes }
        "pan" -> p { pan = vi, notes = map (\n -> if n.pan == vi then n { pan = -1 } else n) p.notes }
        "modDepth" -> p { modDepth = vi, notes = map (\n -> if n.modDepth == vi then n { modDepth = -1 } else n) p.notes }
        "q" -> p { q = vn, notes = map (\n -> if n.q == vn then n { q = -1.0 } else n) p.notes }
        _ -> p { clef = sv }
    Ref.write (modifyPart (const p2) st) env.st
    -- 音色を変えたら、試しに 1 音鳴らす
    when (key == "patch" && not p.rhythm && p.patch /= vi) $ env.api.previewNote vi (lastPitchBefore p st.cursor) patchPreviewMs p.pan
    when (fmtId /= "") $ flip D.setText (if key == "q" then fmtNum vn else show vi) =<< D.qs fmtId
    changed env false
  D.on el "change" \_ -> Ref.write false pushed

-- | 移調の欄 (対象: 選択した音 / パート / 曲全体、半音数)。「移調」ボタンで開閉し、移調しても開いたままにする
setupTranspose :: Env -> Effect Unit -> Effect Unit
setupTranspose env refocus = do
  panel <- D.qs "#trPanel"
  toggle <- D.qs "#scTranspose"
  isOpen <- Ref.new false
  semiEl <- D.qs "#trSemi"
  msg <- D.qs "#trMsg"
  scope <- Ref.new "part"
  let
    showScope = do
      sc <- Ref.read scope
      btns <- D.qsa "#trScope button"
      for_ btns \b -> do
        v <- D.getData b "scope"
        D.setClass b "on" (v == sc)
    semiNow = do
      v <- D.getValue semiEl
      pure (clampI (-maxTranspose) maxTranspose (fromMaybe 0 (Int.fromString (S.trim v))))
    bump d = do
      n <- semiNow
      D.setValue semiEl (show (clampI (-maxTranspose) maxTranspose (n + d)))
      D.setText msg ""
    setOpen o = do
      Ref.write o isOpen
      D.setHidden panel (not o)
      D.setAttr toggle "aria-expanded" (if o then "true" else "false")
    -- 結果の表示 (うまくいったときは赤くしない)
    showMsg ok text = do
      D.setClass msg "ok" ok
      D.setText msg text
  D.on toggle "click" \_ -> do
    o <- not <$> Ref.read isOpen
    when o do
      st <- Ref.read env.st
      -- 音を選んでいれば「選択した音」、そうでなければ「このパート」から始める
      Ref.write (if Set.isEmpty st.sel then "part" else "sel") scope
      showScope
      D.setText msg ""
    setOpen o
    unless o refocus
  btns <- D.qsa "#trScope button"
  for_ btns \b -> D.on b "click" \_ -> do
    v <- D.getData b "scope"
    Ref.write v scope
    showScope
    D.setText msg ""
  D.on' "#trUp" "click" (bump 1)
  D.on' "#trDown" "click" (bump (-1))
  D.on' "#trOctUp" "click" (bump 12)
  D.on' "#trOctDown" "click" (bump (-12))
  D.on semiEl "input" \_ -> D.setText msg ""
  D.on' "#trApply" "click" do
    n <- semiNow
    sc <- Ref.read scope
    r <- transposeScope env sc n
    if r == "" then showMsg true (Txt.score.transposeDone { semi: (if n > 0 then "+" else "") <> show n }) *> refocus
    else showMsg false r
