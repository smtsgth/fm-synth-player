-- | 楽譜エディタ: 五線譜の描画 (canvas)、ミニマップ、マウス・タッチ・キーボードによる編集、パネル
-- |
-- | 楽譜を編集すると MML を生成し直して MML 欄へ書き戻す (AppApi.setMML)。
-- | 音符は id で見分ける (選択は id の集合)。
-- |
-- | 下のモジュールに分かれている (上のものほど下位で、下位は上位を参照しない)
-- |   Score.Editor.Base    状態・定数・座標の計算
-- |   Score.Editor.Draw    五線譜・音符・ミニマップの描画
-- |   Score.Editor.Status  ステータス行・ツールバー・パート一覧・設定欄の表示
-- |   Score.Editor.Edit    編集操作・元に戻す・MML への書き出し
-- |   Score.Editor.Input   マウス・タッチ・キーボード・再生位置の追従
-- |   Score.Editor.Panel   パネルの組み立て
-- |   Score.Editor         MML 欄との同期と初期化 (このモジュール)
module Score.Editor (init) where

import Prelude

import Common (AppApi)
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Number as N
import Data.Set as Set
import Effect (Effect)
import Effect.Ref as Ref
import Score.Editor.Base (Env)
import Score.Editor.Font as F
import Score.Editor.Draw (fitCanvas, render, setupMap)
import Score.Editor.Edit (changed, pushUndo)
import Score.Editor.Input (onKeyDown, onPointerDown, onPointerMove, onPointerUp, tickLoop)
import Score.Editor.Panel (setupPanel)
import Score.Editor.Status (updateStatus)
import Score.Model as SM
import Util (clampI, clampN, fmtNum)
import Web.Canvas as C
import Web.Dom as D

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
  canvas <- D.qs "#scCanvas"
  ctx <- C.getContext canvas
  base <- C.newCanvas
  baseCtx <- C.getContext base
  scroller <- D.qs "#scScroll"
  inner <- D.qs "#scInner"
  st <- Ref.new
    { score: SM.emptyScore, cur: 0, cursor: 0.0, sel: Set.empty, mode: "input", baseLen: 24.0, dotted: false, triplet: false, chordMode: false }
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
  let
    env =
      { api, st, undoStack, redoStack, clip, nextId, exportTimer, lastExported, canvas, ctx, base, baseCtx, scroller, inner, ppt, viewW, viewH, dpr
      , hover, rubber, playTick, renderQueued, cursorQueued, drag, touches, touch, maps, mapDirty
      }
  setupPanel env
  setupMap env "#scHMap" "h"
  setupMap env "#scVMap" "v"
  D.on canvas "pointerdown" (onPointerDown env)
  D.on canvas "pointermove" (onPointerMove env)
  D.on canvas "pointerup" (onPointerUp env)
  D.on canvas "pointercancel" (onPointerUp env)
  D.on canvas "pointerleave" \_ -> do
    hv <- Ref.read hover
    dr <- Ref.read drag
    when (isJust hv && isNothing dr) do
      Ref.write Nothing hover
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
    D.setValue z (fmtNum (clampN lo hi (v * (if D.evDeltaY e < 0.0 then 1.1 else 1.0 / 1.1))))
    D.dispatch z "input"
  D.observeResize scroller (fitCanvas env)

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
    t <- D.setTimeout 700 do
      text <- api.getMML
      last <- Ref.read lastExported
      unless (text == last) do
        pushUndo env
        loadFromMML env text true
    Ref.write t timer
  F.loadGlyphFont (Ref.write true env.mapDirty *> render env)
  fitCanvas env
  D.requestAnimationFrame \_ -> tickLoop env
  -- テスト用
  D.setScoreGlobal (_.score <$> Ref.read st)
