-- | 楽譜エディタの表示の更新: ステータス行・ツールバー・パート一覧・設定欄
module Score.Editor.Status where

import Prelude

import Common (drumJa, trackColor)
import Data.Array as A
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as N
import Data.Set as Set
import Data.String as S
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Icons as Icons
import Mml as Mml
import Score.Editor.Base (Env, barTicks, curKeyOf, curLen, curPart, getView, header, noteLabel, selected, songEnd, staffH, whole)
import Score.Editor.Draw (partIconKey, render)
import Score.Model (Part, Score)
import Util (at, clampI, fmtNum, toN, truncI)
import Web.Dom as D

-- | キャンバスのマウスカーソルの形を変える
setCursorStyle :: Env -> String -> Effect Unit
setCursorStyle env s = D.setStyle env.canvas "cursor" s

-- | 編集するパートを切り替える (選択は解除)。keepScroll が false なら、そのパートが見える位置までスクロールする
selectPart :: Env -> Int -> Boolean -> Effect Unit
selectPart env i keepScroll = do
  st <- Ref.read env.st
  unless (i == st.cur) do
    let cur = clampI 0 (A.length st.score.parts - 1) i
    Ref.write st { cur = cur, sel = Set.empty } env.st
    refreshParts env
    refreshInspector env
    render env
    updateStatus env
    unless keepScroll do
      v <- getView env
      let y = header + toN cur * staffH
      when (y < v.sTop + header || y + staffH > v.sTop + v.h) $ D.setScrollTop env.scroller (max 0.0 (y - header - 10.0))

-- | パート一覧に出す音色の表示 (リズムは「ドラム (リズム)」、それ以外は "@番号 名前")
partLabel :: Env -> Part -> Effect String
partLabel env p =
  if p.rhythm then pure "ドラム (リズム)"
  else do
    n <- env.api.patchName p.patch
    pure ("@" <> show p.patch <> " " <> n)

-- | 左のパート一覧を、いまのパートに合わせて作り直す (行は使い回し、増減だけ足し引きする)
refreshParts :: Env -> Effect Unit
refreshParts env = do
  st <- Ref.read env.st
  box <- D.qs "#scParts"
  let parts = st.score.parts
  rows0 <- D.children box
  for_ (A.drop (A.length parts) rows0) D.removeEl
  forWithIndex_ parts \i p -> do
    rows <- D.children box
    row <- case A.index rows i of
      Just r -> pure r
      Nothing -> do
        r <- D.createElement "div"
        D.setClassName r "prt"
        D.setHTML r "<span class=\"pchip\"></span><span class=\"picon\"></span><span class=\"pinst\"></span><span class=\"pcount\"></span>"
        D.on r "click" \_ -> do
          di <- D.getData r "i"
          selectPart env (fromMaybe 0 (Int.fromString di)) false
        D.appendChild box r
        pure r
    D.setData row "i" (show i)
    D.setClass row "cur" (i == st.cur)
    cs <- D.children row
    for_ (A.index cs 0) \chip -> do
      D.setText chip p.name
      D.setStyle chip "background" (trackColor p.name)
    let ik = partIconKey p
    old <- D.getData row "icon"
    when (old /= ik) do
      D.setData row "icon" ik
      for_ (A.index cs 1) \ic -> D.setHTML ic (Icons.svg ik 20)
    lbl <- partLabel env p
    for_ (A.index cs 2) \e -> D.setText e lbl
    for_ (A.index cs 3) \e -> D.setText e (show (A.length p.notes))
  let
    hasR = A.any _.rhythm parts
    mc = A.length (A.filter (not <<< _.rhythm) parts)
  cnt <- D.qs "#scPartCount"
  D.setText cnt (show mc <> "/" <> show Mml.maxTracks <> (if hasR then " + R" else ""))
  flip D.setDisabled (mc >= Mml.maxTracks) =<< D.qs "#scAddPart"
  flip D.setDisabled hasR =<< D.qs "#scAddDrum"

-- | 選択中の音符・パートの設定欄 (音量・音色・定位・ゲートなど) の表示を、いまの状態に合わせる
refreshInspector :: Env -> Effect Unit
refreshInspector env = do
  st <- Ref.read env.st
  for_ (A.index st.score.parts st.cur) \p -> do
    s <- D.qs "#scPatch"
    D.setDisabled s p.rhythm
    icon <- D.qs "#scPatchIcon"
    D.setHTML icon (Icons.svg (Icons.keyOfPatch (if p.rhythm then 160 else p.patch)) 24)
    if not p.rhythm then do
      opts <- D.options s
      for_ opts \o -> do
        v <- D.getValue o
        n <- env.api.patchName (fromMaybe 0 (Int.fromString v))
        D.setText o ("@" <> v <> " " <> n)
      D.setValue s (show p.patch)
    else D.setValue s ""
    let
      field id val = flip D.setValue val =<< D.qs id
      text id val = flip D.setText val =<< D.qs id
      dis id b = flip D.setDisabled b =<< D.qs id
    field "#scVol" (show p.vol)
    text "#scVolV" (show p.vol)
    field "#scPan" (show p.pan)
    text "#scPanV" (show p.pan)
    dis "#scPan" p.rhythm
    field "#scQ" (show (truncI (N.round p.q)))
    text "#scQV" (fmtNum p.q)
    dis "#scQ" p.rhythm
    field "#scClef" p.clef
    dis "#scClef" p.rhythm
    clefBtns <- D.qsa "#scClefBtns button"
    for_ clefBtns \b -> do
      v <- D.getData b "clef"
      D.setClass b "on" (v == p.clef && not p.rhythm)
      D.setDisabled b p.rhythm
    dis "#scPartUp" (st.cur == 0)
    dis "#scPartDown" (st.cur >= A.length st.score.parts - 1)
    dis "#scPartDel" (A.length st.score.parts <= 1)

-- | ツールバー (入力・選択のモード、音長、付点、3 連符、和音入力、元に戻す・やり直し) の押された状態を更新する
refreshToolbar :: Env -> Effect Unit
refreshToolbar env = do
  st <- Ref.read env.st
  let
    rhythm = maybe false _.rhythm (A.index st.score.parts st.cur)
    noSel = Set.isEmpty st.sel
    s = st.score
  lens <- D.qsa "#scLens button"
  for_ lens \b -> do
    l <- D.getData b "len"
    D.setClass b "on" (N.fromString l == Just st.baseLen)
  modes <- D.qsa "#scMode button"
  for_ modes \b -> do
    m <- D.getData b "mode"
    D.setClass b "on" (m == st.mode)
  let
    tog id on = do
      el <- D.qs id
      D.setClass el "on" on
    dis id b = flip D.setDisabled b =<< D.qs id
  tog "#scDot" st.dotted
  tog "#scChord" st.chordMode
  dis "#scChord" rhythm
  dis "#scDel" noSel
  dis "#scSemiUp" (noSel || rhythm)
  dis "#scSemiDown" (noSel || rhythm)
  flip D.setValue (show (curKeyOf s)) =<< D.qs "#scKey"
  tog "#scTri" st.triplet
  u <- Ref.read env.undoStack
  r <- Ref.read env.redoStack
  dis "#scUndo" (A.null u)
  dis "#scRedo" (A.null r)
  let m = show s.meter.num <> "/" <> show s.meter.den
  ms <- D.qs "#scMeter"
  opts <- D.options ms
  vals <- for' opts D.getValue
  unless (A.elem m vals) $ D.addOption ms m m
  D.setValue ms m
  active <- D.activeElement
  tempo <- D.qs "#scTempo"
  unless (D.isSameEl active tempo) $ D.setValue tempo (fmtNum (maybe 120.0 _.bpm (A.head s.tempos)))
  bars <- D.qs "#scBars"
  unless (D.isSameEl active bars) $ D.setValue bars (show (Int.ceil (songEnd s / barTicks s)))
  setCursorStyle env (if st.mode == "input" then "crosshair" else "default")
  where
  for' xs f = A.foldM (\acc x -> A.snoc acc <$> f x) [] xs

-- | 操作のモード (入力 / 選択など) を切り替える。マウスの下の仮表示は消す
setMode :: Env -> String -> Effect Unit
setMode env m = do
  Ref.modify_ (_ { mode = m }) env.st
  Ref.write Nothing env.hover
  refreshToolbar env
  render env

-- | 和音入力の入・切を切り替える
toggleChord :: Env -> Effect Unit
toggleChord env = do
  Ref.modify_ (\st -> st { chordMode = not st.chordMode }) env.st
  Ref.write Nothing env.hover
  refreshToolbar env
  render env

-- | 音長 (ティック) → 日本語の音符の名前 (全・2分・付点4分・8分3連 …。表にないときは「Ntick」)
lenJa :: Number -> String
lenJa t = case A.find (\(Tuple k _) -> k == t) table of
  Just (Tuple _ s) -> s
  Nothing -> fmtNum t <> "tick"
  where
  table =
    [ Tuple 192.0 "全", Tuple 144.0 "付点2分", Tuple 96.0 "2分", Tuple 72.0 "付点4分", Tuple 64.0 "2分3連", Tuple 48.0 "4分", Tuple 36.0 "付点8分"
    , Tuple 32.0 "4分3連", Tuple 24.0 "8分", Tuple 18.0 "付点16分", Tuple 16.0 "8分3連", Tuple 12.0 "16分", Tuple 9.0 "付点32分", Tuple 8.0 "16分3連"
    , Tuple 6.0 "32分", Tuple 4.0 "32分3連", Tuple 3.0 "64分"
    ]

-- | ティック → "N小節 M拍" (拍に収まらない端数は + ティック数)
posText :: Score -> Number -> String
posText s tick =
  let
    bar = barTicks s
    beat = whole / toN s.meter.den
    b = N.floor (tick / bar)
    inBar = tick - b * bar
    bt = N.floor (inBar / beat)
    rest = inBar - bt * beat
  in
    show (truncI b + 1) <> "小節 " <> show (truncI bt + 1) <> "拍" <> (if rest /= 0.0 then "+" <> fmtNum rest else "")

-- | ステータス行を更新する。カーソル位置・入力の音長・和音入力か・選択中の音 (1 つなら音名と長さ、和音ならその音名、複数なら個数) を表示する
updateStatus :: Env -> Effect Unit
updateStatus env = do
  st <- Ref.read env.st
  let
    p = curPart st
    k = curKeyOf st.score
    sel = selected st
    base = "カーソル " <> posText st.score st.cursor <> " ・ 長さ " <> lenJa (curLen st)
      <> (if st.chordMode && not p.rhythm then " ・ 和音入力" else "")
    selS = case sel of
      [ n ] -> " ・ 選択: " <> (if p.rhythm then at "" n.drum drumJa else noteLabel k n.note) <> " " <> lenJa n.len
      _ | A.length sel > 1 ->
        let
          t0 = maybe 0.0 _.tick (A.head sel)
          chord = not p.rhythm && A.all (\n -> n.tick == t0) sel
        in
          if chord then " ・ 和音: " <> S.joinWith " " (map (noteLabel k) (A.sort (map _.note sel)))
          else " ・ " <> show (A.length sel) <> " 個選択"
      _ -> ""
  el <- D.qs "#scStatus"
  D.setText el (base <> selS)
  refreshToolbar env
