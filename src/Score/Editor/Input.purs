-- | 楽譜エディタの入力: マウス・タッチ・キーボード、再生位置の追従
module Score.Editor.Input where

import Prelude

import Data.Array as A
import Data.Foldable (foldl, for_, maximum, minimum)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Number as N
import Data.Set as Set
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Mml as Mml
import Score.Editor.Base (Env, Loc, St, View, clefOf, clefRef, curKeyOf, curLen, curPart, drumPos, eighth, extendEnd, findLast, getView, headOff, header, keyedOf, ls, modifyPart, posAt, posOfNote, selected, songEnd, staffH, tpq, whole, xOf, yOfPos)
import Score.Editor.Draw (render, renderCursor)
import Score.Editor.Edit (afterLenChange, changed, copySel, deleteSelection, flushExport, insertNote, paste, preview, pushUndo, redo, selectPart, setBaseLen, setCursorStyle, setMode, shiftSel, toggleChord, transposeSel, undo, updateStatus)
import Score.Model as SM
import Score.Model (Part, SNote)
import Util (at, clampI, clampN, fmtNum, truncI)
import Web.Dom as D

-- | マウス・タッチの位置を、キャンバス上の座標・行 (パート)・時刻 (ティック) に直す。行が範囲外なら -1
locate :: Env -> D.Event -> Effect Loc
locate env ev = do
  rc <- D.rect env.canvas
  v <- getView env
  st <- Ref.read env.st
  let
    x = D.evX ev - rc.left
    y = D.evY ev - rc.top
    row = Int.floor ((y - header + v.sTop) / staffH)
    rawTick = (x - v.gutter + v.sl - headOff) / v.ppt
  pure { x, y, row: if row >= 0 && row < A.length st.score.parts then row else -1, rawTick }

-- | 置ける位置の間隔: いまの音長と 1/4 拍 (16 分音符) の細かい方。3 連符のときは音長の単位
gridTicks :: St -> Number
gridTicks st = if st.triplet then curLen st else min (curLen st) (tpq / 4.0)

-- | 時刻を、置ける位置 (gridTicks の倍数) に丸める
snapTick :: St -> Number -> Number
snapTick st raw =
  let g = gridTicks st
  in max 0.0 (N.round (raw / g) * g)

-- | どのドラムの位置からもこれ以上離れていたら、番号 0 のドラムにする
drumReach :: Int
drumReach = 99

-- | 五線上の位置に一番近いドラムの番号。同じ距離のものが複数あるときは、alt なら後の方を選ぶ
nearestDrum :: Int -> Boolean -> Int
nearestDrum pos alt =
  (foldl (\acc i ->
    let d = let q = drumPos i - pos in if q < 0 then -q else q
    in if d < acc.bd || (d == acc.bd && alt) then { best: i, bd: d } else acc) { best: 0, bd: drumReach } (A.range 0 (SCU.length Mml.drums - 1))).best

-- | クリックした y 座標が表す値。リズムはドラム番号、メロディは調号どおりの音のノート番号 (範囲内に収める)
valueAt :: View -> Int -> Part -> Int -> Number -> Boolean -> Int
valueAt v k p row y alt =
  let pos = posAt v row y
  in if p.rhythm then nearestDrum pos alt else clampI SM.noteMin SM.noteMax (keyedOf k (pos + clefRef (clefOf p)))

-- | 音符をつかめる範囲 (px): 符頭の中心から右の幅、左右のずれ、縦のずれ。音の長さの帯は少し手前から当たる
headWidth :: Number
headWidth = 6.0

hitSlopX :: Number
hitSlopX = 9.0

hitSlopY :: Number
hitSlopY = 5.0

hitBefore :: Number
hitBefore = 10.0

-- | 近さを比べるとき、縦のずれを重く見る倍率
hitWeightY :: Number
hitWeightY = 2.0

-- | 座標のすぐ近くにある音符を探す。横 hitSlopX・縦 hitSlopY 以内で、一番近いものを返す
noteAt :: View -> St -> Int -> Number -> Number -> Maybe SNote
noteAt v st row x y = case A.index st.score.parts row of
  Nothing -> Nothing
  Just p ->
    let
      k = curKeyOf st.score
      cand = A.takeWhile (\n -> xOf v n.tick + headOff <= v.w + 20.0) p.notes
      step acc n =
        let
          hx = xOf v n.tick + headOff
          xe = xOf v (n.tick + n.len)
          hy = yOfPos v row (posOfNote k p n)
          dy = N.abs (y - hy)
          dx = if x < hx then hx - x else if x <= max (hx + headWidth) xe then 0.0 else x - xe
          d = dx + dy * hitWeightY
        in
          if xe < x - hitBefore || dy > hitSlopY || dx > hitSlopX then acc
          else if d < acc.bd then { bd: d, best: Just n } else acc
    in
      (foldl step { bd: N.infinity, best: Nothing } cand).best

-- | 和音にするか (和音モード、または Alt を押しながら)
joinWanted :: St -> Part -> Boolean -> Boolean
joinWanted st p alt = not p.rhythm && (st.chordMode || alt)

-- | 左の帯 (パート名) か上の帯 (小節番号) を押したか。帯の操作は、マウスもタッチも clickBand で同じ
inBand :: View -> Loc -> Boolean
inBand v l = l.x < v.gutter || l.y < header

-- | 左の帯はパート選択、上の帯はカーソル移動
clickBand :: Env -> View -> Loc -> Effect Unit
clickBand env v l =
  if l.x < v.gutter then when (l.row >= 0) $ selectPart env l.row false
  else do
    Ref.modify_ (\st -> st { cursor = snapTick st l.rawTick, sel = Set.empty }) env.st
    render env
    updateStatus env

-- | 楽譜の上の位置 l を押したときの、マウス・ペン (onPointerDown) とタップ (tapAt) に共通の前半。
-- |
-- | 左の帯・上の帯なら clickBand に任せて終わり。五線の上なら、そのパートを選んでから、続きの処理 k に次の 4 つを渡す。
-- |   v 見え方 (スクロール・拡大)、st 編集の状態、p 選んだパート、hit その位置にある音符 (無ければ Nothing)
-- | どのパートの行でもない所 (下の余白など) では何もしない
onStaff :: Env -> Loc -> (View -> St -> Part -> Maybe SNote -> Effect Unit) -> Effect Unit
onStaff env l k = do
  v <- getView env
  before <- Ref.read env.st
  if inBand v l then clickBand env v l
  else when (l.row >= 0) do
    when (l.row /= before.cur) $ selectPart env l.row true
    -- パートを選ぶと状態が変わるので、読み直したものを渡す
    st <- Ref.read env.st
    k v st (curPart st) (noteAt v st st.cur l.x l.y)

-- | マウス・ペンを押したとき (タッチは onTouchDown)。
-- | 左の帯はパート選択、上の帯 (小節番号) はカーソル移動、右クリックは音符の削除。
-- | 音符の上ならドラッグ開始 (Shift で選択に追加・解除)。空きでは、入力モードなら音符を置いてドラッグを始め、
-- | 選択モードなら範囲選択を始める。Shift は音高を近いドラムに寄せる・Alt は和音にする
onPointerDown :: Env -> D.Event -> Effect Unit
onPointerDown env ev
  | D.evPointerType ev == "touch" = onTouchDown env ev
  | D.evButton ev == 1 = pure unit
  | otherwise = do
      D.focus env.scroller
      l <- locate env ev
      onStaff env l \v st p hit -> do
        if D.evButton ev == 2 then -- 右クリック: 削除
          for_ hit \h -> do
            pushUndo env
            Ref.write ((modifyPart (\q -> q { notes = A.filter (\n -> n.id /= h.id) q.notes }) st) { sel = Set.delete h.id st.sel }) env.st
            changed env false
        else do
          D.preventDefault ev
          D.setPointerCapture env.canvas (D.evPointerId ev)
          case hit of
            Just h ->
              if D.evShift ev then do
                Ref.write st { sel = Set.toggle h.id st.sel } env.st
                render env
              else do
                Ref.write st { sel = if Set.member h.id st.sel then st.sel else Set.singleton h.id, cursor = h.tick } env.st
                preview env p h
                startDrag env l false Nothing
            Nothing ->
              if st.mode == "input" then do
                let tick = snapTick st l.rawTick
                insertNote env tick (valueAt v (curKeyOf st.score) p st.cur l.y (D.evShift ev)) { join: joinWanted st p (D.evAlt ev), noUndo: false, keepCursor: false }
                st2 <- Ref.read env.st
                let placed = A.find (\n -> Set.member n.id st2.sel) (curPart st2).notes
                startDrag env l true (map (\n -> if p.rhythm then n.drum else n.note) placed)
                changed env false
              else do
                Ref.write st { sel = if D.evShift ev then st.sel else Set.empty, cursor = snapTick st l.rawTick } env.st
                Ref.write (Just { x0: l.x, y0: l.y, x1: l.x, y1: l.y }) env.rubber
                render env
        updateStatus env

-- | 音符のドラッグを始める。選択中の音符の元の位置を覚える (fresh は置いた直後か)。lastPreview は直前に鳴らした音 (同じ音を鳴らし続けない)
startDrag :: Env -> Loc -> Boolean -> Maybe Int -> Effect Unit
startDrag env l fresh lastPreview = do
  st <- Ref.read env.st
  let
    p = curPart st
    k = curKeyOf st.score
  Ref.write
    ( Just
        { x0: l.x, y0: l.y, raw0: l.rawTick, moved: fresh, fresh, undoPushed: fresh
        , orig: selected st <#> \m -> { id: m.id, tick: m.tick, note: m.note, drum: m.drum, pos: posOfNote k p m }
        , lastPreview
        }
    )
    env.drag

-- | クリックと区別するため無視する動きの大きさ (px)。横と縦
dragThresholdX :: Number
dragThresholdX = 4.0

dragThresholdY :: Number
dragThresholdY = 3.0

-- | 範囲選択で、枠の少し外の音符も拾う余白と、枠とみなす最小の大きさ (px)
rubberPad :: Number
rubberPad = 4.0

rubberMinSize :: Number
rubberMinSize = 3.0

-- | 指がこれ以上動いたら、タップではなくスクロールとみなす (px)
panThreshold :: Number
panThreshold = 8.0

-- | ドラッグ中の移動。横は時刻、縦は音高を動かし (置ける位置に丸める)、音高が変わったら試聴する。
-- | 置いた直後のドラッグ (fresh) は時刻を動かさず、音高だけ変える。dragThreshold 以内の動きは無視する。
-- | 離したときに finishDrag で確定する
dragMove :: Env -> Loc -> Effect Unit
dragMove env l = do
  md <- Ref.read env.drag
  for_ md \d0 -> do
    let
      dxPix = l.x - d0.x0
      dyPix = l.y - d0.y0
    unless (not d0.moved && N.abs dxPix < dragThresholdX && N.abs dyPix < dragThresholdY) do
      unless d0.undoPushed $ pushUndo env
      st <- Ref.read env.st
      let
        p = curPart st
        k = curKeyOf st.score
        g = gridTicks st
        dt = if d0.fresh then 0.0 else N.round ((l.rawTick - d0.raw0) / g) * g
        dpos = truncI (N.round (-dyPix / (ls / 2.0)))
        minTick = fromMaybe 0.0 (minimum (map _.tick d0.orig))
        dtc = max dt (-minTick)
        origById = Map.fromFoldable (map (\o -> Tuple o.id o) d0.orig)
        upd n = case Map.lookup n.id origById of
          Nothing -> n
          Just o ->
            let n1 = n { tick = o.tick + dtc }
            in
              if p.rhythm then n1 { drum = if dpos /= 0 then nearestDrum (o.pos + dpos) false else o.drum }
              else if dpos /= 0 then n1 { note = clampI SM.noteMin SM.noteMax (keyedOf k ((SM.spell o.note k).d + dpos)) }
              else n1 { note = o.note }
        p2 = SM.sortNotes (p { notes = map upd p.notes })
      Ref.write (modifyPart (const p2) st) env.st
      let first = A.head d0.orig >>= \o -> A.find (\n -> n.id == o.id) p2.notes
      lp <- case first of
        Just n -> do
          let val = if p.rhythm then n.drum else n.note
          if Just val /= d0.lastPreview then do
            preview env p2 n
            pure (Just val)
          else pure d0.lastPreview
        Nothing -> pure d0.lastPreview
      Ref.write (Just d0 { moved = true, undoPushed = true, lastPreview = lp }) env.drag
      render env
      updateStatus env

-- | マウス・ペンが動いたとき。ドラッグ中なら音符を動かす、範囲選択中なら枠を広げる、何もなければ置く位置のゴースト表示と、カーソルの形を決める
onPointerMove :: Env -> D.Event -> Effect Unit
onPointerMove env ev
  | D.evPointerType ev == "touch" = onTouchMove env ev
  | otherwise = do
      l <- locate env ev
      rub <- Ref.read env.rubber
      dr <- Ref.read env.drag
      case rub of
        Just rb -> do
          Ref.write (Just rb { x1 = l.x, y1 = l.y }) env.rubber
          render env
        Nothing ->
          if isJust dr then dragMove env l
          else do
            st <- Ref.read env.st
            v <- getView env
            hv <- Ref.read env.hover
            -- 入力位置の予告
            if st.mode == "input" && l.row >= 0 && l.x > v.gutter && l.y > header then do
              let
                p = fromMaybe (curPart st) (A.index st.score.parts l.row)
                onNote = noteAt v st l.row l.x l.y
                h = case onNote of
                  Just _ -> Nothing
                  Nothing -> Just { row: l.row, tick: snapTick st l.rawTick, value: valueAt v (curKeyOf st.score) p l.row l.y (D.evShift ev), join: joinWanted st p (D.evAlt ev) }
              when (h /= hv) do
                Ref.write h env.hover
                render env
              setCursorStyle env (if isJust onNote then "grab" else "crosshair")
            else do
              when (isJust hv) do
                Ref.write Nothing env.hover
                render env
              setCursorStyle env (if l.row >= 0 && isJust (noteAt v st l.row l.x l.y) then "grab" else "default")

-- | ドラッグを終える。動いていれば、動いた音符と重なる音を調整して MML に書き戻す
-- | (「元に戻す」の履歴は、最初に動いたとき dragMove が積んである)
finishDrag :: Env -> Effect Unit
finishDrag env = do
  md <- Ref.read env.drag
  Ref.write Nothing env.drag
  for_ md \d ->
    if d.moved then do
      Ref.modify_ (\st -> modifyPart (SM.resolveOverlaps st.sel true) st) env.st
      changed env false
    else render env

-- | マウス・ペンを離したとき。範囲選択なら枠の中の音符を選択し、ドラッグ中なら finishDrag
onPointerUp :: Env -> D.Event -> Effect Unit
onPointerUp env ev
  | D.evPointerType ev == "touch" = onTouchUp env ev
  | otherwise = do
      rub <- Ref.read env.rubber
      case rub of
        Just rb -> do
          st <- Ref.read env.st
          v <- getView env
          let
            p = curPart st
            k = curKeyOf st.score
            x0 = min rb.x0 rb.x1
            x1 = max rb.x0 rb.x1
            y0 = min rb.y0 rb.y1
            y1 = max rb.y0 rb.y1
            inside n =
              let
                x = xOf v n.tick + headOff
                y = yOfPos v st.cur (posOfNote k p n)
              in
                x >= x0 - rubberPad && x <= x1 + rubberPad && y >= y0 - rubberPad && y <= y1 + rubberPad
          when (x1 - x0 > rubberMinSize || y1 - y0 > rubberMinSize) $
            Ref.write st { sel = Set.union st.sel (Set.fromFoldable (map _.id (A.filter inside p.notes))) } env.st
          Ref.write Nothing env.rubber
          render env
          updateStatus env
        Nothing -> do
          dr <- Ref.read env.drag
          when (isJust dr) $ finishDrag env

-- | 直角三角形の斜辺の長さ (2 点間の距離)
hypot :: Number -> Number -> Number
hypot a b = N.sqrt (a * a + b * b)

-- | タッチで押したとき。2 本の指なら拡大縮小 (ピンチ)。1 本なら、選択中の音符の上ならドラッグ、それ以外は「保留」にして、動いたらスクロール、離したらタップとして扱う
onTouchDown :: Env -> D.Event -> Effect Unit
onTouchDown env ev = do
  D.preventDefault ev
  D.setPointerCapture env.canvas (D.evPointerId ev)
  Ref.modify_ (Map.insert (D.evPointerId ev) { x: D.evX ev, y: D.evY ev }) env.touches
  ts <- Ref.read env.touches
  let n = Map.size ts
  if n == 2 then do
    dr <- Ref.read env.drag
    when (isJust dr) $ finishDrag env
    z <- D.qs "#scZoom"
    z0 <- fromMaybe 1.0 <<< N.fromString <$> D.getValue z
    let
      ps = A.fromFoldable (Map.values ts)
      d = case ps of
        [ a, b ] -> hypot (a.x - b.x) (a.y - b.y)
        _ -> 1.0
    l <- locate env ev
    Ref.write (Just { mode: "pinch", id: D.evPointerId ev, x0: 0.0, y0: 0.0, sl: 0.0, st: 0.0, loc: l, d0: if d == 0.0 then 1.0 else d, z0 }) env.touch
  else when (n <= 2) do
    l <- locate env ev
    sl <- D.scrollLeft env.scroller
    sTop <- D.scrollTop env.scroller
    st <- Ref.read env.st
    v <- getView env
    let base = { mode: "pending", id: D.evPointerId ev, x0: D.evX ev, y0: D.evY ev, sl, st: sTop, loc: l, d0: 1.0, z0: 1.0 }
    Ref.write (Just base) env.touch
    when (l.row == st.cur && l.x > v.gutter && l.y > header) do
      case noteAt v st st.cur l.x l.y of
        Just h | Set.member h.id st.sel -> do
          Ref.write (Just base { mode = "drag" }) env.touch
          startDrag env l false Nothing
        _ -> pure unit

-- | タッチが動いたとき。ピンチは指の間隔の変化で拡大率を変え、ドラッグは音符を動かし、保留は少し動いたらスクロールに切り替える
onTouchMove :: Env -> D.Event -> Effect Unit
onTouchMove env ev = do
  ts0 <- Ref.read env.touches
  when (Map.member (D.evPointerId ev) ts0) do
    Ref.modify_ (Map.insert (D.evPointerId ev) { x: D.evX ev, y: D.evY ev }) env.touches
    ts <- Ref.read env.touches
    mt <- Ref.read env.touch
    for_ mt \t ->
      if t.mode == "pinch" && Map.size ts >= 2 then do
        let
          ps = A.fromFoldable (Map.values ts)
          d = case A.take 2 ps of
            [ a, b ] -> hypot (a.x - b.x) (a.y - b.y)
            _ -> t.d0
        z <- D.qs "#scZoom"
        lo <- D.getMin z
        hi <- D.getMax z
        D.setValue z (fmtNum (clampN lo hi (t.z0 * (d / t.d0))))
        D.dispatch z "input"
      else when (D.evPointerId ev == t.id) do
        let
          dx = D.evX ev - t.x0
          dy = D.evY ev - t.y0
        if t.mode == "drag" then dragMove env =<< locate env ev
        else do
          let mode = if t.mode == "pending" && hypot dx dy > panThreshold then "pan" else t.mode
          when (mode /= t.mode) $ Ref.write (Just t { mode = mode }) env.touch
          when (mode == "pan") do
            D.setScrollLeft env.scroller (t.sl - dx)
            D.setScrollTop env.scroller (t.st - dy)

-- | タッチを離したとき。ドラッグは確定し、保留のまま離したらタップ (tapAt) として扱う
onTouchUp :: Env -> D.Event -> Effect Unit
onTouchUp env ev = do
  Ref.modify_ (Map.delete (D.evPointerId ev)) env.touches
  mt <- Ref.read env.touch
  for_ mt \t ->
    if t.mode == "pinch" then do
      ts <- Ref.read env.touches
      when (Map.isEmpty ts) $ Ref.write Nothing env.touch
    else when (D.evPointerId ev == t.id) do
      if t.mode == "drag" then finishDrag env
      else when (t.mode == "pending" && D.evType ev == "pointerup") $ tapAt env t.loc
      Ref.write Nothing env.touch

-- | タップの処理 (マウスの押下に近い)。左の帯はパート選択、上の帯はカーソル移動、音符なら選択 (選択モードでは追加・解除)、空きなら入力モードで置く
tapAt :: Env -> Loc -> Effect Unit
tapAt env l =
  onStaff env l \v st p hit -> do
    case hit of
      -- 音符の上: 選択モードでは選択に足す・外す (指では Shift が使えないため)。入力モードではその音だけを選ぶ
      Just h -> do
        Ref.write st { sel = if st.mode == "select" then Set.toggle h.id st.sel else Set.singleton h.id, cursor = h.tick } env.st
        preview env p h
      -- 空いている所: 入力モードなら音符を置き、選択モードなら選択を外してカーソルを移す
      Nothing ->
        if st.mode == "input" then do
          insertNote env (snapTick st l.rawTick) (valueAt v (curKeyOf st.score) p st.cur l.y false) { join: joinWanted st p false, noUndo: false, keepCursor: false }
          changed env false
        else Ref.write st { sel = Set.empty, cursor = snapTick st l.rawTick } env.st
    render env
    updateStatus env

-- | キー (C〜B の英字) → 音名の番号 (C = 0 … B = 6)。音名キーで音を入力する
letterKeys :: Map.Map String Int
letterKeys = Map.fromFoldable [ Tuple "KeyC" 0, Tuple "KeyD" 1, Tuple "KeyE" 2, Tuple "KeyF" 3, Tuple "KeyG" 4, Tuple "KeyA" 5, Tuple "KeyB" 6 ]

-- | 数字キー 1〜6 の音長 (全音符〜32 分音符)
keyLengths :: Array Number
keyLengths = [ whole, whole / 2.0, whole / 4.0, eighth, whole / 16.0, whole / 32.0 ]

-- | 数字キー (テンキーも) → 音長
lenKeys :: Map.Map String Number
lenKeys = Map.fromFoldable
  (A.concatMap (\pre -> A.mapWithIndex (\i len -> Tuple (pre <> show (i + 1)) len) keyLengths) [ "Digit", "Numpad" ])

-- | tick より前で一番近い音の高さ (和音は一番下の音)。無ければ、ヘ音記号なら C3、それ以外は中央のド (C4)。
-- | キー入力で音名を押したとき、近いオクターブを選ぶ基準
lastPitchBefore :: Part -> Number -> Int
lastPitchBefore p tick =
  let
    -- 和音は一番下の音
    r = foldl (\acc n -> if n.tick >= tick || acc.stop then acc { stop = true } else if n.tick /= acc.lastTick then acc { last = Just n.note, lastTick = n.tick } else acc)
      { last: Nothing, lastTick: -1.0, stop: false }
      p.notes
  in
    fromMaybe (Mml.noteOfC (if clefOf p == "bass" then 3 else 4)) r.last

-- | 楽譜エディタのキー操作。楽譜がフォーカスされているときだけ反応し、鍵盤の PC キー演奏には渡さない。
-- |   音名 C D E F G A B : その音を入力 (調号どおり。Shift で半音上。直前の音に一番近いオクターブを選ぶ)
-- |   H : 和音入力の入・切 (入のとき、または Alt を押しながらだと、直前の和音の上に音を重ねる)
-- |   リズムパートでは英字キーがドラム (Mml.drums の文字)。Shift を押すとカーソルを戻して同時に重ねる
-- |   1〜6 (テンキー可) : 音長 (全〜32 分)、. : 付点、/ : 3 連符、R : 休符、N : 入力・選択モードの切り替え
-- |   ← → : カーソル移動 (音符があればその音符へ)、Ctrl + ← → : 選択した音を音長ぶん左右へ移動、Home / End : 先頭・終わりへ
-- |   ↑ ↓ : 選択した音を半音移調 (Shift でオクターブ)、Delete : 選択を削除、Backspace : 選択を削除 (無ければ直前の音を削除)
-- |   Ctrl+Z / Ctrl+Shift+Z / Ctrl+Y : 元に戻す・やり直し、Ctrl+C / X / V : コピー・切り取り・貼り付け、Ctrl+A : 全選択
-- |   Space : 再生・停止、Esc : 再生を止めて選択を解除
onKeyDown :: Env -> D.Event -> Effect Unit
onKeyDown env e = when (D.isSameEl (D.evTarget e) env.scroller) do
  st <- Ref.read env.st
  let
    code = D.evCode e
    shift = D.evShift e
  handled <- if D.evCtrl e then ctrlKey env st code shift else plainKey env st code shift (D.evAlt e)
  when handled $ D.preventDefault e
  D.stopPropagation e -- 鍵盤の PC キー演奏に渡さない
  updateStatus env

-- | Ctrl を押しながらのキー (元に戻す・コピー・貼り付け・全選択・選択の左右移動)。扱ったら true
ctrlKey :: Env -> St -> String -> Boolean -> Effect Boolean
ctrlKey env st code shift = case code of
  "KeyZ" -> done (if shift then redo env else undo env)
  "KeyY" -> done (redo env)
  "KeyC" -> done (copySel env false)
  "KeyX" -> done (copySel env true)
  "KeyV" -> done (paste env)
  "KeyA" -> done do
    Ref.write st { sel = Set.fromFoldable (map _.id (curPart st).notes) } env.st
    render env
    updateStatus env
  "ArrowLeft" -> done (shiftSel env (-(curLen st)))
  "ArrowRight" -> done (shiftSel env (curLen st))
  _ -> pure false

-- | Ctrl を押していないときのキー。扱ったら true。
-- | パートの種類で意味が変わる英字 (ドラム・音名) は、ほかのキーに当てはまらないときに letterKey で扱う
plainKey :: Env -> St -> String -> Boolean -> Boolean -> Effect Boolean
plainKey env st code shift alt = case code of
  "Space" -> done (togglePlay env)
  "Escape" -> done do
    pl <- env.api.isPlaying
    when pl env.api.stop
    Ref.write st { sel = Set.empty } env.st
    render env
    updateStatus env
  "KeyN" | not p.rhythm -> done (setMode env (if st.mode == "input" then "select" else "input")) -- リズムパートの N はタンバリン
  "Period" -> dot
  "NumpadDecimal" -> dot
  "Slash" -> triplet
  "NumpadDivide" -> triplet
  "Delete" -> done (void (deleteSelection env))
  "Backspace" -> done (backspace env st)
  "ArrowUp" -> done (transposeSel env (if shift then 12 else 1))
  "ArrowDown" -> done (transposeSel env (if shift then -12 else -1))
  "ArrowLeft" -> done (moveCursor env (-1.0))
  "ArrowRight" -> done (moveCursor env 1.0)
  "Home" -> done (jumpTo env st 0.0)
  "End" -> done (jumpTo env st (songEnd st.score))
  "KeyR" -> done (restInput env)
  _ -> case Map.lookup code lenKeys of
    Just len -> done (setBaseLen env len)
    Nothing -> letterKey env st code shift alt
  where
  p = curPart st
  dot = done do
    Ref.write st { dotted = not st.dotted } env.st
    afterLenChange env
  triplet = done do
    Ref.write st { triplet = not st.triplet } env.st
    afterLenChange env

-- | 処理をして「扱った」を返す
done :: Effect Unit -> Effect Boolean
done f = f *> pure true

-- | カーソルを時刻 tick へ移して、そこが見えるようにする (Home / End)
jumpTo :: Env -> St -> Number -> Effect Unit
jumpTo env st tick = do
  Ref.write st { cursor = tick } env.st
  scrollToTick env tick
  render env
  updateStatus env

-- | 選択を削除する。選択が無ければ、カーソルより前の最後の音を削除してそこへ戻る
backspace :: Env -> St -> Effect Unit
backspace env st = do
  d <- deleteSelection env
  unless d do
    for_ (findLast (\n -> n.tick < st.cursor) (curPart st).notes) \prev -> do
      pushUndo env
      Ref.write ((modifyPart (\q -> q { notes = A.filter (\n -> n.id /= prev.id) q.notes }) st) { cursor = prev.tick }) env.st
      changed env false

-- | 英字キーで音を置く。リズムパートはドラム (Mml.drums の文字)、それ以外は音名と H (和音入力の切り替え)
letterKey :: Env -> St -> String -> Boolean -> Boolean -> Effect Boolean
letterKey env st code shift alt
  | (curPart st).rhythm =
      let letter = SCU.drop 3 code
      in
        if SCU.take 3 code == "Key" && SCU.length letter == 1 then case S.indexOf (S.Pattern letter) Mml.drums of
          Just di -> done (inputDrum env st di shift)
          Nothing -> pure false
        else pure false
  | code == "KeyH" = done (toggleChord env)
  | otherwise = case Map.lookup code letterKeys of
      Just l -> done (inputPitch env st l shift (st.chordMode || alt))
      Nothing -> pure false

-- | ドラム di を置く。同じ位置に続けて打つと重ねる (Shift でカーソルを戻して同時打ち)
inputDrum :: Env -> St -> Int -> Boolean -> Effect Unit
inputDrum env st di shift = do
  let tick = if shift then max 0.0 (st.cursor - curLen st) else st.cursor
  insertNote env tick di { join: false, noUndo: false, keepCursor: false }
  when shift $ Ref.modify_ (\s -> s { cursor = tick + curLen s }) env.st
  changed env false
  followCursor env

-- | 音名 l (C = 0 … B = 6) の音を置く。調号どおりで、Shift は半音上げる。
-- | chord なら直前の和音の一番上の音より上に重ね、そうでなければ直前の音に一番近いオクターブに置く
inputPitch :: Env -> St -> Int -> Boolean -> Boolean -> Effect Unit
inputPitch env st l shift chord = do
  let
    p = curPart st
    semi = at 0 l SM.naturalPC + at 0 l (SM.keyAccs (curKeyOf st.score)) + (if shift then 1 else 0)
    prevTick = foldl (\m n -> if n.tick < st.cursor && n.tick > m then n.tick else m) (-1.0) p.notes
  if chord && prevTick >= 0.0 then do
    let
      top = fromMaybe 0 (maximum (map _.note (A.filter (\n -> n.tick == prevTick) p.notes)))
      m = A.find (_ > top) (map (\o -> Mml.noteOfC o + semi) (A.range 0 (Mml.maxOctave + 1)))
    for_ m \mm -> when (mm <= SM.noteMax) do
      insertNote env prevTick mm { join: true, noUndo: false, keepCursor: true }
      changed env false
  else do
    let
      ref = lastPitchBefore p st.cursor
      cands = A.filter (\m -> m >= SM.noteMin && m <= SM.noteMax) (map (\o -> Mml.noteOfC o + semi) (A.range (-1) (Mml.maxOctave + 1)))
      dist m = let d = m - ref in if d < 0 then -d else d
      best = foldl (\b m -> case b of
        Nothing -> Just m
        Just x -> if dist m < dist x then Just m else b) Nothing cands
    for_ best \b -> do
      insertNote env st.cursor b { join: false, noUndo: false, keepCursor: false }
      changed env false
      followCursor env

-- | 入力で進んだカーソルが見えるように、楽譜を送る
followCursor :: Env -> Effect Unit
followCursor env = scrollToTick env <<< _.cursor =<< Ref.read env.st

-- | カーソルを動かす。音符があれば前後の音符へ (同じ時刻の音は和音として選択して試聴)、無ければ音長ぶん動かす
moveCursor :: Env -> Number -> Effect Unit
moveCursor env dir = do
  st <- Ref.read env.st
  let
    p = curPart st
    target =
      if dir < 0.0 then findLast (\n -> n.tick < st.cursor) p.notes
      else A.find (\n -> n.tick > st.cursor || (n.tick == st.cursor && not (Set.member n.id st.sel))) p.notes
  case target of
    Just t -> do
      Ref.write st { cursor = t.tick, sel = Set.fromFoldable (map _.id (A.filter (\n -> n.tick == t.tick) p.notes)) } env.st
      preview env p t
    Nothing -> Ref.write st { cursor = max 0.0 (st.cursor + dir * curLen st), sel = Set.empty } env.st
  scrollToTick env =<< _.cursor <$> Ref.read env.st
  render env

-- | 休符を入力する。カーソル位置から音長ぶんの音を消してカーソルを進める
restInput :: Env -> Effect Unit
restInput env = do
  pushUndo env
  st <- Ref.read env.st
  let
    len = curLen st
    st2 = (modifyPart (SM.clearRange st.cursor (st.cursor + len)) st) { cursor = st.cursor + len, sel = Set.empty }
  Ref.write (extendEnd st2) env.st
  changed env false
  scrollToTick env (st.cursor + len)

-- | 位置がこれより端に近づいたらスクロールする余白と、スクロールした後の左の余白 (px)
scrollMarginLeft :: Number
scrollMarginLeft = 20.0

scrollMarginRight :: Number
scrollMarginRight = 60.0

scrollLead :: Number
scrollLead = 60.0

-- | 再生位置を追うときの、右端の余白と、スクロールした後の左の余白 (px)
followMargin :: Number
followMargin = 40.0

followLead :: Number
followLead = 30.0

-- | 時刻が見える位置になるよう、横にスクロールする (見えているときは動かさない)
scrollToTick :: Env -> Number -> Effect Unit
scrollToTick env tick = do
  v <- getView env
  let x = v.gutter + tick * v.ppt
  if x < v.sl + v.gutter + scrollMarginLeft then D.setScrollLeft env.scroller (max 0.0 (x - v.gutter - scrollLead))
  else when (x > v.sl + v.w - scrollMarginRight) $ D.setScrollLeft env.scroller (x - v.gutter - scrollLead)

-- | 再生中なら止め、止まっていればカーソル位置から再生する
togglePlay :: Env -> Effect Unit
togglePlay env = do
  pl <- env.api.isPlaying
  if pl then env.api.stop
  else playFrom env =<< _.cursor <$> Ref.read env.st

-- | 指定した時刻 (ティック) から再生する。書き戻し待ちの編集があれば先に MML へ反映する
playFrom :: Env -> Number -> Effect Unit
playFrom env tick = do
  t <- Ref.read env.exportTimer
  when (t /= 0) $ flushExport env
  st <- Ref.read env.st
  env.api.play (SM.tickToSec st.score.tempos tick)

-- | 再生位置の表示を更新するループ (毎フレーム)。再生位置が動いたときだけカーソルを描き直し、「追従」がオンなら画面外へ出る前にスクロールする
tickLoop :: Env -> Effect Unit
tickLoop env = do
  t <- env.api.songTime
  st <- Ref.read env.st
  old <- Ref.read env.playTick
  let nt = SM.secToTick st.score.tempos <$> t
  when (nt /= old) do
    Ref.write nt env.playTick
    follow <- D.getChecked =<< D.qs "#scFollow"
    dr <- Ref.read env.drag
    rub <- Ref.read env.rubber
    for_ nt \n -> when (follow && isNothing dr && isNothing rub) do
      v <- getView env
      let x = v.gutter + n * v.ppt
      when (x < v.sl + v.gutter || x > v.sl + v.w - followMargin) $ D.setScrollLeft env.scroller (x - v.gutter - followLead)
    renderCursor env
  D.requestAnimationFrame \_ -> tickLoop env
