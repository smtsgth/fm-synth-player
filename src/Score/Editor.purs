-- | 楽譜エディタ: 五線譜の描画 (canvas)、ミニマップ、マウス・タッチ・キーボードによる編集、パネル
-- |
-- | 楽譜を編集すると MML を生成し直して MML 欄へ書き戻す (AppApi.setMML)。
-- | 音符は id で見分ける (選択は id の集合)。
module Score.Editor (init) where

import Prelude

import Common (AppApi, drumJa, trackColor)
import Data.Array as A
import Data.Foldable (foldl, for_, maximum, minimum, sum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.Set as Set
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (replace) as Re
import Data.String.Regex.Flags (noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Data.Tuple (Tuple(..))
import Effect (Effect, foreachE, forE)
import Effect.Ref as Ref
import Icons as Icons
import Mml as Mml
import Presets (patchFamilies)
import Score.Model (Part, SNote, Score)
import Score.Model as SM
import Util (at, clampI, clampN, fmtNum, parseNum, toN, truncI)
import Web.Canvas as C
import Web.Dom as D

-- ================================================================== 定数
tpq :: Number
tpq = toN Mml.tpq

whole :: Number
whole = Mml.whole

-- | 五線の間隔
ls :: Number
ls = 7.0

-- | 1 パートの高さ
staffH :: Number
staffH = 104.0

-- | 行の上端から第 5 線まで (上にパート名を出す)
staffTop :: Number
staffTop = 42.0

-- | 上の小節番号の帯
header :: Number
header = 26.0

-- | 拍の位置から符頭までのずれ
headOff :: Number
headOff = 11.0

colLine = "#a3abb7" :: String
colBar = "#7c8694" :: String
colNote = "#1a202c" :: String
colOther = "#4a5568" :: String
colSel = "#0d9488" :: String
colCursor = "#dd6b20" :: String
colPlay = "#e53e3e" :: String
colCurRow = "rgba(13, 148, 136, 0.05)" :: String
colGhost = "rgba(13, 148, 136, 0.55)" :: String
colRest = "#4a5568" :: String
colBand = "#f3f5f8" :: String
colBandLine = "#d5dae1" :: String

glyphFont :: String
glyphFont = "\"Segoe UI Symbol\", \"Noto Music\", \"Apple Symbols\", \"Bravura\", serif"

drumChar :: Int -> String
drumChar d = SCU.slice d (d + 1) Mml.drums

-- | 打楽器の五線上の位置 (ト音記号の第 1 線 = 0、1 つ上の間 = 1 …)
drumPosOf :: String -> Int
drumPosOf k = case k of
  "B" -> 1
  "F" -> 2
  "L" -> 3
  "P" -> 4
  "S" -> 5
  "W" -> 5
  "M" -> 6
  "T" -> 7
  "Y" -> 8
  "H" -> 9
  "O" -> 9
  "C" -> 10
  "K" -> 11
  "U" -> 11
  "N" -> 12
  "G" -> 13
  "X" -> -1
  "Q" -> -2
  _ -> 0

-- | 打楽器の符頭の形
drumHeadOf :: String -> String
drumHeadOf k = case k of
  "P" -> "x"
  "W" -> "x"
  "Y" -> "x"
  "H" -> "x"
  "O" -> "xo"
  "C" -> "x"
  "K" -> "d"
  "U" -> "t"
  "N" -> "x"
  "G" -> "t"
  "X" -> "x"
  "Q" -> "d"
  _ -> "n"

drumPos :: Int -> Int
drumPos d = drumPosOf (drumChar d)

-- | 調号の位置 (ト音記号の五線上。ヘ音記号は 2 つ下)
sharpPos :: Array Int
sharpPos = [ 8, 5, 9, 6, 3, 7, 4 ]

flatPos :: Array Int
flatPos = [ 4, 7, 3, 6, 2, 5, 1 ]

modP :: Int -> Int -> Int
modP a m = ((a `mod` m) + m) `mod` m

divF :: Int -> Int -> Int
divF a b = Int.floor (toN a / toN b)

floorN :: Number -> Number
floorN = N.floor

ceilN :: Number -> Number
ceilN = N.ceil

-- ================================================================== 状態
type St =
  { score :: Score
  , cur :: Int
  , cursor :: Number
  , sel :: Set.Set Int
  , mode :: String
  , baseLen :: Number
  , dotted :: Boolean
  , triplet :: Boolean
  , chordMode :: Boolean
  }

type Snap = { score :: Score, cur :: Int, cursor :: Number }

type Hover = { row :: Int, tick :: Number, value :: Int, join :: Boolean }

type Rubber = { x0 :: Number, y0 :: Number, x1 :: Number, y1 :: Number }

type Drag =
  { x0 :: Number
  , y0 :: Number
  , raw0 :: Number
  , moved :: Boolean
  , fresh :: Boolean
  , undoPushed :: Boolean
  , orig :: Array { id :: Int, tick :: Number, note :: Int, drum :: Int, pos :: Int }
  , lastPreview :: Maybe Int
  }

type Loc = { x :: Number, y :: Number, row :: Int, rawTick :: Number }

type Touch =
  { mode :: String, id :: Int, x0 :: Number, y0 :: Number, sl :: Number, st :: Number, loc :: Loc, d0 :: Number, z0 :: Number }

type MapView =
  { kind :: String
  , cv :: D.Element
  , ctx :: C.Ctx
  , base :: D.Element
  , baseCtx :: C.Ctx
  , dims :: Ref.Ref { w :: Number, h :: Number, dpr :: Number }
  }

type Env =
  { api :: AppApi
  , st :: Ref.Ref St
  , undoStack :: Ref.Ref (Array Snap)
  , redoStack :: Ref.Ref (Array Snap)
  , clip :: Ref.Ref (Maybe { rhythm :: Boolean, notes :: Array SNote, span :: Number })
  , nextId :: Ref.Ref Int
  , exportTimer :: Ref.Ref Int
  , lastExported :: Ref.Ref String
  , canvas :: D.Element
  , ctx :: C.Ctx
  , scroller :: D.Element
  , inner :: D.Element
  , ppt :: Ref.Ref Number
  , viewW :: Ref.Ref Number
  , viewH :: Ref.Ref Number
  , dpr :: Ref.Ref Number
  , hover :: Ref.Ref (Maybe Hover)
  , rubber :: Ref.Ref (Maybe Rubber)
  , playTick :: Ref.Ref (Maybe Number)
  , renderQueued :: Ref.Ref Boolean
  , drag :: Ref.Ref (Maybe Drag)
  , touches :: Ref.Ref (Map.Map Int { x :: Number, y :: Number })
  , touch :: Ref.Ref (Maybe Touch)
  , maps :: Ref.Ref (Array MapView)
  , mapDirty :: Ref.Ref Boolean
  }

-- ================================================================== 補助
barTicks :: Score -> Number
barTicks s = SM.barTicksOf s.meter

curKeyOf :: Score -> Int
curKeyOf s = fromMaybe 0 s.key

curLen :: St -> Number
curLen st =
  let
    t1 = if st.dotted then st.baseLen * 1.5 else st.baseLen
    t2 = if st.triplet then (t1 * 2.0) / 3.0 else t1
  in
    max 1.0 (N.round t2)

melodicCount :: Score -> Int
melodicCount s = A.length (A.filter (not <<< _.rhythm) s.parts)

songEnd :: Score -> Number
songEnd s = max s.endTick (SM.notesEnd s.parts)

curPart :: St -> Part
curPart st = fromMaybe (SM.newPart "A" false 0) (A.index st.score.parts st.cur)

-- | 今のパートを書き換える
modifyPart :: (Part -> Part) -> St -> St
modifyPart f st = st { score = st.score { parts = fromMaybe st.score.parts (A.modifyAt st.cur f st.score.parts) } }

selected :: St -> Array SNote
selected st = A.filter (\n -> Set.member n.id st.sel) (curPart st).notes

extendEnd :: St -> St
extendEnd st =
  let
    bar = barTicks st.score
  in
    if st.cursor > st.score.endTick then st { score = st.score { endTick = ceilN (st.cursor / bar) * bar } } else st

clefOf :: Part -> String
clefOf p
  | p.rhythm = "perc"
  | p.clef /= "auto" = p.clef
  | A.null p.notes = if p.patch >= 32 && p.patch < 40 then "bass" else "treble"
  | otherwise =
      let arr = A.sort (map _.note p.notes)
      in if at 0 (A.length arr / 2) arr < 57 then "bass" else "treble"

-- | 第 1 線の音 (全音階番号): G2 / E4
clefRef :: String -> Int
clefRef c = if c == "bass" then 18 else 30

naturalOf :: Int -> Int
naturalOf d = (divF d 7 + 1) * 12 + at 0 (modP d 7) SM.naturalPC

-- | 全音階番号 d の音を、調号どおりの高さにする
keyedOf :: Int -> Int -> Int
keyedOf k d = naturalOf d + at 0 (modP d 7) (SM.keyAccs k)

posOfNote :: Int -> Part -> SNote -> Int
posOfNote k p n = if p.rhythm then drumPos n.drum else (SM.spell n.note k).d - clefRef (clefOf p)

gutterOf :: Int -> Number
gutterOf k = 72.0 + toN (abs k) * 7.0 + 24.0
  where
  abs x = if x < 0 then -x else x

-- | 描画・位置計算に使う今の見え方
type View = { sl :: Number, sTop :: Number, gutter :: Number, ppt :: Number, w :: Number, h :: Number, dpr :: Number }

getView :: Env -> Effect View
getView env = do
  st <- Ref.read env.st
  sl <- D.scrollLeft env.scroller
  sTop <- D.scrollTop env.scroller
  ppt <- Ref.read env.ppt
  w <- Ref.read env.viewW
  h <- Ref.read env.viewH
  dpr <- Ref.read env.dpr
  pure { sl, sTop, gutter: gutterOf (curKeyOf st.score), ppt, w, h, dpr }

xOf :: View -> Number -> Number
xOf v tick = v.gutter + tick * v.ppt - v.sl

rowTop :: View -> Int -> Number
rowTop v row = header + toN row * staffH - v.sTop

staffBottom :: View -> Int -> Number
staffBottom v row = rowTop v row + staffTop + 4.0 * ls

yOfPos :: View -> Int -> Int -> Number
yOfPos v row pos = staffBottom v row - toN pos * (ls / 2.0)

-- 調号に合わせた音名 (例: B♭4)
noteLabel :: Int -> Int -> String
noteLabel k midi =
  let sp = SM.spell midi k
  in SCU.slice (modP sp.d 7) (modP sp.d 7 + 1) "CDEFGAB" <> (if sp.acc > 0 then "♯" else if sp.acc < 0 then "♭" else "") <> show (divF sp.d 7)

-- ================================================================== 音長の形
type Shape = { ticks :: Number, typ :: Int, dots :: Int, tri :: Boolean }

shapes :: Array Shape
shapes = A.concatMap
  ( \typ ->
      let t = whole / toN typ
      in [ { ticks: t, typ, dots: 0, tri: false } ]
        <> (if typ <= 32 then [ { ticks: t * 1.5, typ, dots: 1, tri: false } ] else [])
        <> (if typ >= 2 && typ <= 32 then [ { ticks: (t * 2.0) / 3.0, typ, dots: 0, tri: true } ] else [])
  )
  [ 1, 2, 4, 8, 16, 32, 64 ]

shapeGreedy :: Array Shape
shapeGreedy = A.reverse (A.sortWith _.ticks (A.filter (not <<< _.tri) shapes))

shapeExact :: Number -> Maybe Shape
shapeExact t = A.find (\s -> s.ticks == t) shapes

shape3 :: Shape
shape3 = { ticks: 3.0, typ: 64, dots: 0, tri: false }

-- | 音長 (tick) を音符の形に分解
shapesOf :: Number -> Array Shape
shapesOf ticks = case shapeExact ticks of
  Just s -> [ s ]
  Nothing ->
    let
      go rem out
        | rem >= 3.0 && A.length out < 6 = case A.find (\g -> g.ticks <= rem) shapeGreedy of
            Just s -> go (rem - s.ticks) (A.snoc out s)
            Nothing -> out
        | otherwise = out
      r = go ticks []
    in
      if A.null r then [ shape3 ] else r

log2i :: Int -> Int
log2i n = if n <= 1 then 0 else 1 + log2i (n / 2)

-- ================================================================== 編集操作
snapshot :: Env -> Effect Snap
snapshot env = do
  st <- Ref.read env.st
  pure { score: st.score, cur: st.cur, cursor: st.cursor }

pushUndo :: Env -> Effect Unit
pushUndo env = do
  s <- snapshot env
  Ref.modify_ (\u -> let u2 = A.snoc u s in if A.length u2 > 200 then A.drop 1 u2 else u2) env.undoStack
  Ref.write [] env.redoStack

restore :: Env -> Snap -> Effect Unit
restore env s = do
  Ref.modify_ (\st -> st { score = s.score, cur = clampI 0 (A.length s.score.parts - 1) s.cur, cursor = s.cursor, sel = Set.empty }) env.st
  Ref.modify_ (max (SM.maxId s.score + 1)) env.nextId

undo :: Env -> Effect Unit
undo env = do
  u <- Ref.read env.undoStack
  for_ (A.last u) \s -> do
    cur <- snapshot env
    Ref.modify_ (_ `A.snoc` cur) env.redoStack
    Ref.write (fromMaybe [] (A.init u)) env.undoStack
    restore env s
    changed env false

redo :: Env -> Effect Unit
redo env = do
  r <- Ref.read env.redoStack
  for_ (A.last r) \s -> do
    cur <- snapshot env
    Ref.modify_ (_ `A.snoc` cur) env.undoStack
    Ref.write (fromMaybe [] (A.init r)) env.redoStack
    restore env s
    changed env false

-- | 編集後: 並べ直し・描画・MML への書き戻し
changed :: Env -> Boolean -> Effect Unit
changed env noExport = do
  Ref.modify_ (\st -> st { score = st.score { parts = map SM.sortNotes st.score.parts } }) env.st
  refreshParts env
  refreshInspector env
  updateStatus env
  updateSize env
  render env
  D.clearTimeout =<< Ref.read env.exportTimer
  Ref.write 0 env.exportTimer
  unless noExport do
    t <- D.setTimeout 250 (flushExport env)
    Ref.write t env.exportTimer

flushExport :: Env -> Effect Unit
flushExport env = do
  D.clearTimeout =<< Ref.read env.exportTimer
  Ref.write 0 env.exportTimer
  st <- Ref.read env.st
  let text = SM.exportMML st.score ""
  Ref.write text env.lastExported
  env.api.setMML text

newId :: Env -> Effect Int
newId env = Ref.modify (_ + 1) env.nextId

-- | 音符を置く。join: 同じ時刻の音に重ねて和音にする (長さは既にある和音に合わせる)
insertNote :: Env -> Number -> Int -> { join :: Boolean, noUndo :: Boolean, keepCursor :: Boolean } -> Effect Unit
insertNote env tick value opts = do
  st0 <- Ref.read env.st
  id <- newId env
  let
    p = curPart st0
    len = case A.find (\m -> m.tick == tick) p.notes of
      Just mate | not p.rhythm && opts.join -> mate.len
      _ -> curLen st0
    n = (if p.rhythm then SM.mkNote tick len (-1) value else SM.mkNote tick len (clampI SM.noteMin SM.noteMax value) (-1)) { id = id }
  unless opts.noUndo $ pushUndo env
  let
    p2 = SM.resolveOverlaps (Set.singleton id) opts.join (p { notes = A.snoc p.notes n })
    placed = A.find (\m -> m.id == id) p2.notes
    sel = case placed of
      Just _ -> Set.singleton id
      Nothing -> -- 同じ音が既にあった
        case A.find (\m -> m.tick == tick && (if p.rhythm then m.drum == value else m.note == n.note)) p2.notes of
          Just same -> Set.singleton same.id
          Nothing -> Set.empty
    st1 = (modifyPart (const p2) st0) { sel = sel }
    st2 = if opts.keepCursor then st1 else st1 { cursor = tick + len }
  Ref.write (extendEnd st2) env.st
  preview env p2 (fromMaybe n placed)

preview :: Env -> Part -> SNote -> Effect Unit
preview env p n =
  if p.rhythm then env.api.previewDrum n.drum 200
  else env.api.previewNote (if n.patch >= 0 then n.patch else p.patch) n.note 280 (if n.pan >= 0 then n.pan else p.pan)

deleteSelection :: Env -> Effect Boolean
deleteSelection env = do
  st <- Ref.read env.st
  if Set.isEmpty st.sel then pure false
  else do
    pushUndo env
    Ref.write ((modifyPart (\p -> p { notes = A.filter (\n -> not (Set.member n.id st.sel)) p.notes }) st) { sel = Set.empty }) env.st
    changed env false
    pure true

transposeSel :: Env -> Int -> Effect Unit
transposeSel env semi = do
  st <- Ref.read env.st
  let p = curPart st
  unless (Set.isEmpty st.sel || p.rhythm) do
    pushUndo env
    let
      p2 = p { notes = map (\n -> if Set.member n.id st.sel then n { note = clampI SM.noteMin SM.noteMax (n.note + semi) } else n) p.notes }
    Ref.write (modifyPart (const p2) st) env.st
    for_ (A.find (\n -> Set.member n.id st.sel) p2.notes) (preview env p2)
    changed env false

shiftSel :: Env -> Number -> Effect Unit
shiftSel env dt0 = do
  st <- Ref.read env.st
  let
    sel = selected st
    minTick = fromMaybe 0.0 (minimum (map _.tick sel))
    dt = if minTick + dt0 < 0.0 then -minTick else dt0
  unless (A.null sel || dt == 0.0) do
    pushUndo env
    let
      st2 = modifyPart (\p -> SM.resolveOverlaps st.sel true (p { notes = map (\n -> if Set.member n.id st.sel then n { tick = n.tick + dt } else n) p.notes })) st
    Ref.write st2 { cursor = max 0.0 (st.cursor + dt) } env.st
    changed env false

setLenOfSel :: Env -> Effect Unit
setLenOfSel env = do
  st <- Ref.read env.st
  unless (Set.isEmpty st.sel) do
    pushUndo env
    let
      len = curLen st
      st2 = modifyPart (\p -> SM.resolveOverlaps st.sel true (p { notes = map (\n -> if Set.member n.id st.sel then n { len = len } else n) p.notes })) st
      sel2 = selected st2
      last = foldl (\a b -> case a of
        Nothing -> Just b
        Just x -> if b.tick > x.tick then Just b else a) Nothing sel2
    Ref.write (case last of
      Just l -> st2 { cursor = l.tick + l.len }
      Nothing -> st2) env.st
    changed env false

copySel :: Env -> Boolean -> Effect Unit
copySel env cut = do
  st <- Ref.read env.st
  let list = A.sortWith _.tick (selected st)
  for_ (A.head list) \first -> do
    let
      t0 = first.tick
      span = fromMaybe 0.0 (maximum (map (\n -> n.tick + n.len) list)) - t0
    Ref.write (Just { rhythm: (curPart st).rhythm, notes: map (\n -> n { tick = n.tick - t0 }) list, span }) env.clip
    when cut $ void (deleteSelection env)

paste :: Env -> Effect Unit
paste env = do
  st <- Ref.read env.st
  mc <- Ref.read env.clip
  let p = curPart st
  case mc of
    Just clip | clip.rhythm == p.rhythm -> do
      pushUndo env
      added <- A.foldM (\acc n -> do
        id <- newId env
        pure (A.snoc acc (n { tick = n.tick + st.cursor, id = id }))) [] clip.notes
      let
        ids = Set.fromFoldable (map _.id added)
        p1 = if p.rhythm then p else SM.clearRange st.cursor (st.cursor + clip.span) p
        p2 = SM.resolveOverlaps ids true (p1 { notes = p1.notes <> added })
        st2 = (modifyPart (const p2) st) { sel = ids, cursor = st.cursor + clip.span }
      Ref.write (extendEnd st2) env.st
      changed env false
    _ -> pure unit

-- ================================================================== 大きさ・描画の予約
updateSize :: Env -> Effect Unit
updateSize env = do
  st <- Ref.read env.st
  ppt <- Ref.read env.ppt
  cw <- D.clientWidth env.scroller
  ch <- D.clientHeight env.scroller
  let
    s = st.score
    g = gutterOf (curKeyOf s)
    bar = barTicks s
    endBars = ceilN (songEnd s / bar) + 4.0
  -- canvas (sticky) が表示領域ぶんの高さを占めるので、内側は表示領域より小さくしない
  D.setStyle env.inner "width" (fmtNum (max cw (g + endBars * bar * ppt + 40.0)) <> "px")
  D.setStyle env.inner "height" (fmtNum (max ch (header + toN (A.length s.parts) * staffH + 12.0)) <> "px")
  Ref.write true env.mapDirty

fitCanvas :: Env -> Effect Unit
fitCanvas env = do
  dpr <- D.devicePixelRatio
  w <- D.clientWidth env.scroller
  h <- D.clientHeight env.scroller
  Ref.write dpr env.dpr
  Ref.write w env.viewW
  Ref.write h env.viewH
  C.setCanvasSize env.canvas (max 1 (truncI (N.round (w * dpr)))) (max 1 (truncI (N.round (h * dpr))))
  D.setStyle env.canvas "width" (fmtNum w <> "px")
  D.setStyle env.canvas "height" (fmtNum h <> "px")
  updateSize env
  render env

render :: Env -> Effect Unit
render env = do
  q <- Ref.read env.renderQueued
  unless q do
    Ref.write true env.renderQueued
    D.requestAnimationFrame \_ -> do
      Ref.write false env.renderQueued
      draw env

-- ================================================================== 描画
draw :: Env -> Effect Unit
draw env = do
  st <- Ref.read env.st
  v <- getView env
  pt <- Ref.read env.playTick
  rub <- Ref.read env.rubber
  let
    c = env.ctx
    s = st.score
    bar = barTicks s
    t0 = max 0.0 ((v.sl - 20.0) / v.ppt)
    t1 = (v.sl + v.w) / v.ppt + 1.0
    end = songEnd s
    firstRow = max 0 (Int.floor ((v.sTop - header) / staffH))
    lastRow = min (A.length s.parts - 1) (Int.floor ((v.sTop + v.h) / staffH))
  C.setTransform c v.dpr 0.0 0.0 v.dpr 0.0 0.0
  C.clearRect c 0.0 0.0 v.w v.h
  C.setFill c "#ffffff"
  C.fillRect c 0.0 0.0 v.w v.h
  C.save c
  C.beginPath c
  C.rectPath c v.gutter header (v.w - v.gutter) (v.h - header)
  C.clip c
  forE firstRow (lastRow + 1) \r -> drawPartRow env st v r t0 t1 bar end
  -- カーソル・再生位置
  when (isJust (A.index s.parts st.cur)) do
    let
      x = xOf v st.cursor + headOff - 7.0
      y = rowTop v st.cur + 28.0
    C.setFill c "rgba(221, 107, 32, 0.10)"
    C.fillRect c x y (max 3.0 (curLen st * v.ppt)) (staffH - 32.0)
    C.setFill c colCursor
    C.fillRect c x y 2.0 (staffH - 32.0)
  for_ pt \t -> do
    C.setFill c colPlay
    C.fillRect c (xOf v t + headOff - 6.0) header 2.0 v.h
  for_ rub \rb -> do
    C.setStroke c colSel
    C.setFill c "rgba(13, 148, 136, 0.1)"
    let
      x = min rb.x0 rb.x1
      y = min rb.y0 rb.y1
      w = N.abs (rb.x1 - rb.x0)
      h = N.abs (rb.y1 - rb.y0)
    C.fillRect c x y w h
    C.strokeRect c (x + 0.5) (y + 0.5) w h
  C.restore c

  -- 上の帯: 小節番号・テンポ
  C.setFill c colBand
  C.fillRect c 0.0 0.0 v.w header
  C.save c
  C.beginPath c
  C.rectPath c v.gutter 0.0 (v.w - v.gutter) header
  C.clip c
  C.setFont c "bold 13px ui-monospace, Consolas, monospace"
  C.setTextBaseline c "middle"
  let
    bw = bar * v.ppt
    every = if bw < 22.0 then 8 else if bw < 44.0 then 4 else if bw < 64.0 then 2 else 1
    b0 = Int.floor (t0 / bar)
    b1 = Int.ceil (t1 / bar)
  forE b0 (b1 + 1) \b -> when (toN b * bar < t1 && b `mod` every == 0) do
    C.setFill c (if toN b * bar < end then "#3c4552" else "#b8bfca")
    C.fillText c (show (b + 1)) (xOf v (toN b * bar) + 4.0) (header / 2.0 + 1.0)
  C.setFill c colCursor
  for_ s.tempos \tp -> unless (tp.tick < t0 - 200.0 || tp.tick > t1) do
    C.fillText c ("♩=" <> fmtNum tp.bpm) (xOf v tp.tick + 34.0) (header / 2.0 + 1.0)
  for_ pt \t -> do
    C.setFill c colPlay
    C.fillRect c (xOf v t + headOff - 6.0) 0.0 2.0 header
  C.restore c

  -- 左の帯: パート名・音部記号・調号・拍子
  C.setFill c "#fafbfc"
  C.fillRect c 0.0 header v.gutter (v.h - header)
  C.save c
  C.beginPath c
  C.rectPath c 0.0 header v.gutter (v.h - header)
  C.clip c
  forE firstRow (lastRow + 1) \r -> drawGutter c st v r
  C.restore c
  C.setFill c colBandLine
  C.fillRect c (v.gutter - 1.0) 0.0 1.0 v.h
  C.fillRect c 0.0 (header - 1.0) v.w 1.0
  -- パート名 (五線の上。楽譜の側へはみ出してよい)
  C.save c
  C.beginPath c
  C.rectPath c 0.0 header v.w (v.h - header)
  C.clip c
  forE firstRow (lastRow + 1) \r -> drawPartLabel env c st v r
  C.restore c
  drawMaps env

drawGutter :: C.Ctx -> St -> View -> Int -> Effect Unit
drawGutter c st v r = for_ (A.index st.score.parts r) \p -> do
  let
    top = rowTop v r
    sb = staffBottom v r
    clef = clefOf p
    k = curKeyOf st.score
  when (r == st.cur) do
    C.setFill c "rgba(13, 148, 136, 0.10)"
    C.fillRect c 0.0 top v.gutter staffH
  -- 五線 (左端)
  C.setFill c colLine
  forE 0 5 \i -> C.fillRect c 40.0 (sb - toN i * ls) (v.gutter - 40.0) 1.0
  C.fillRect c 40.0 (sb - 4.0 * ls) 1.0 (4.0 * ls + 1.0)
  C.setFill c colNote
  if clef == "perc" then do
    C.fillRect c 52.0 (sb - 3.0 * ls) 3.0 (2.0 * ls)
    C.fillRect c 58.0 (sb - 3.0 * ls) 3.0 (2.0 * ls)
  else do
    C.setTextBaseline c "alphabetic"
    C.setTextAlign c "center"
    if clef == "treble" then do
      C.setFont c (fmtNum (ls * 6.2) <> "px " <> glyphFont)
      C.fillText c "\x1D11E" 56.0 (sb + ls * 0.95)
    else do
      C.setFont c (fmtNum (ls * 4.4) <> "px " <> glyphFont)
      C.fillText c "\x1D122" 56.0 (sb - ls * 0.95)
    -- 調号
    let shift = if clef == "bass" then -2 else 0
    C.setFont c (fmtNum (ls * 2.3) <> "px " <> glyphFont)
    C.setTextBaseline c "middle"
    forE 0 (if k < 0 then -k else k) \i -> do
      let pos = (if k > 0 then at 0 i sharpPos else at 0 i flatPos) + shift
      C.fillText c (if k > 0 then "♯" else "♭") (74.0 + toN i * 7.0) (sb - toN pos * (ls / 2.0) + (if k > 0 then 0.5 else -2.0))
  -- 拍子記号
  let
    ka = if clef == "perc" then 0 else if k < 0 then -k else k
    tx = 72.0 + toN ka * 7.0 + 10.0
  C.setTextAlign c "center"
  C.setTextBaseline c "middle"
  C.setFont c ("bold " <> fmtNum (ls * 2.2) <> "px Georgia, \"Times New Roman\", serif")
  C.setFill c colNote
  C.fillText c (show st.score.meter.num) tx (sb - 3.0 * ls)
  C.fillText c (show st.score.meter.den) tx (sb - 1.0 * ls)
  C.setTextAlign c "left"

-- ================================================================== ミニマップ
-- 横: 曲全体 (全パートの音の並び)。縦: パートの一覧。どちらも今見えている範囲を枠で示し、クリック・ドラッグでそこへ移動する。
darker :: String -> Int -> String
darker col l = Re.replace (Re.unsafeRegex "\\d+%\\)$" Re.noFlags) (show l <> "%)") col

setupMap :: Env -> String -> String -> Effect Unit
setupMap env id kind = do
  cv <- D.qs id
  ctx <- C.getContext cv
  base <- C.newCanvas
  baseCtx <- C.getContext base
  dims <- Ref.new { w: 0.0, h: 0.0, dpr: 1.0 }
  Ref.modify_ (_ `A.snoc` { kind, cv, ctx, base, baseCtx, dims }) env.maps
  let
    apply e = do
      r <- D.rect cv
      if kind == "h" then do
        let f = clampN 0.0 1.0 ((D.evX e - r.left) / r.width)
        iw <- D.offsetWidth env.inner
        cw <- D.clientWidth env.scroller
        D.setScrollLeft env.scroller (f * iw - cw / 2.0)
      else do
        let f = clampN 0.0 1.0 ((D.evY e - r.top) / r.height)
        ih <- D.offsetHeight env.inner
        ch <- D.clientHeight env.scroller
        D.setScrollTop env.scroller (f * ih - ch / 2.0)
  D.on cv "pointerdown" \e -> when (D.evButton e == 0) do
    D.preventDefault e
    D.setPointerCapture cv (D.evPointerId e)
    apply e
  D.on cv "pointermove" \e -> do
    cap <- D.hasPointerCapture cv (D.evPointerId e)
    when cap (apply e)
  -- ミニマップ上のホイールは楽譜をスクロール
  D.onActive cv "wheel" \e -> do
    D.preventDefault e
    if kind == "h" then do
      sl <- D.scrollLeft env.scroller
      let d = if D.evDeltaY e /= 0.0 then D.evDeltaY e else D.evDeltaX e
      D.setScrollLeft env.scroller (sl + d * 4.0)
    else do
      sTop <- D.scrollTop env.scroller
      D.setScrollTop env.scroller (sTop + D.evDeltaY e * 2.0)
  parent <- D.parentEl cv
  D.observeResize parent do
    Ref.write true env.mapDirty
    render env

fitMap :: MapView -> Effect { w :: Number, h :: Number, dpr :: Number }
fitMap m = do
  parent <- D.parentEl m.cv
  w <- D.clientWidth parent
  h <- D.clientHeight parent
  d <- D.devicePixelRatio
  old <- Ref.read m.dims
  unless (w == old.w && h == old.h && d == old.dpr) do
    Ref.write { w, h, dpr: d } m.dims
    let
      cw = max 1 (truncI (N.round (w * d)))
      ch = max 1 (truncI (N.round (h * d)))
    C.setCanvasSize m.cv cw ch
    C.setCanvasSize m.base cw ch
  pure { w, h, dpr: d }

-- | 音の高さの範囲 (パートごと)
pitchRange :: Part -> Tuple Int Int
pitchRange p
  | p.rhythm || A.null p.notes = Tuple 0 1
  | otherwise =
      let ns = map _.note p.notes
      in Tuple (fromMaybe 0 (minimum ns) - 1) (fromMaybe 0 (maximum ns) + 1)

-- | パートの音を (x0..x1, y0..y1) の帯に小さく描く
drawMiniNotes :: C.Ctx -> Part -> Number -> Number -> Number -> Number -> (Number -> Number) -> String -> Effect Unit
drawMiniNotes c p x0 x1 y0 y1 xOfTick color = do
  let
    Tuple lo hi = pitchRange p
    span = toN (max 1 (hi - lo))
    nh = clampN 1.0 3.0 ((y1 - y0) / span)
  C.setFill c color
  foreachE p.notes \n -> do
    let
      xa = xOfTick n.tick
      xb = xOfTick (n.tick + n.len)
    unless (xb < x0 || xa > x1) do
      let
        y =
          if p.rhythm then y0 + (y1 - y0) * (1.0 - toN (drumPos n.drum + 3) / 17.0)
          else y0 + (y1 - y0) * (1.0 - toN (n.note - lo) / span)
      C.fillRect c xa (y - nh / 2.0) (max 1.0 (xb - xa - 0.5)) nh

partIconKey :: Part -> String
partIconKey p = if p.rhythm then "kit" else Icons.keyOfPatch p.patch

drawMapBases :: Env -> MapView -> MapView -> Effect Unit
drawMapBases env mh mv = do
  st <- Ref.read env.st
  ppt <- Ref.read env.ppt
  contentW <- D.offsetWidth env.inner
  contentH <- D.offsetHeight env.inner
  let
    s = st.score
    parts = s.parts
    gutter = gutterOf (curKeyOf s)
    bar = barTicks s
  -- 横
  dh <- fitMap mh
  let c = mh.baseCtx
  C.setTransform c dh.dpr 0.0 0.0 dh.dpr 0.0 0.0
  C.setFill c "#ffffff"
  C.fillRect c 0.0 0.0 dh.w dh.h
  let
    hx tick = ((gutter + tick * ppt) / contentW) * dh.w
    barW = hx bar - hx 0.0
    step = if barW >= 4.0 then 1 else if barW >= 1.0 then 4 else 16
    lastTick = (contentW - gutter) / ppt
    nBars = Int.floor (lastTick / bar)
  forE 0 (nBars / step + 1) \k -> do
    let b = k * step
    C.setFill c (if b `mod` (step * 4) == 0 then "#d5dae1" else "#edf0f3")
    C.fillRect c (N.round (hx (toN b * bar))) 0.0 1.0 dh.h
  let band = (dh.h - 4.0) / toN (max 1 (A.length parts))
  forWithIndex_ parts \r p -> do
    let y0 = 2.0 + toN r * band
    when (band >= 4.0 && r `mod` 2 == 1) do
      C.setFill c "rgba(0, 0, 0, 0.025)"
      C.fillRect c 0.0 y0 dh.w band
    let m = min 1.5 (band * 0.15)
    drawMiniNotes c p 0.0 dh.w (y0 + m) (y0 + band - m) hx (darker (trackColor p.name) 42)
  -- 縦
  dv <- fitMap mv
  let cv = mv.baseCtx
  C.setTransform cv dv.dpr 0.0 0.0 dv.dpr 0.0 0.0
  C.setFill cv "#fafbfc"
  C.fillRect cv 0.0 0.0 dv.w dv.h
  let
    vy py = (py / contentH) * dv.h
    endT = max bar (ceilN (songEnd s / bar) * bar)
  forWithIndex_ parts \r p -> do
    let
      y0 = vy (header + toN r * staffH)
      y1 = vy (header + toN (r + 1) * staffH)
      hgt = y1 - y0
      col = trackColor p.name
    C.setFill cv "#ffffff"
    C.fillRect cv 0.0 y0 dv.w hgt
    C.setFill cv col
    C.fillRect cv 0.0 y0 5.0 (max 1.0 (hgt - 1.0))
    C.setFill cv "rgba(0, 0, 0, 0.08)"
    C.fillRect cv 0.0 (y1 - 1.0) dv.w 1.0
    -- 音の並び (横は曲全体)
    let top = if hgt >= 30.0 then y0 + 18.0 else y0 + 2.0
    when (y1 - 3.0 > top) $ drawMiniNotes cv p 8.0 (dv.w - 3.0) top (y1 - 3.0) (\t -> 8.0 + (t / endT) * (dv.w - 11.0)) (darker col 50)
    -- 名前とアイコン
    when (hgt >= 13.0) do
      let
        fs = clampN 9.0 12.0 (floorN (hgt * 0.55))
        ty = if hgt >= 30.0 then y0 + 9.0 else y0 + hgt / 2.0
      C.setFont cv ("bold " <> fmtNum fs <> "px system-ui, sans-serif")
      C.setTextBaseline cv "middle"
      C.setTextAlign cv "left"
      tw <- C.measureText cv p.name
      C.setFill cv "rgba(255, 255, 255, 0.85)"
      C.fillRect cv 7.0 (ty - fs / 2.0 - 1.0) (min (dv.w - 8.0) (tw + (if dv.w >= 80.0 then 22.0 else 4.0))) (fs + 2.0)
      C.setFill cv "#1f2933"
      C.fillText cv p.name 8.0 (ty + 0.5)
      when (dv.w >= 80.0) $ Icons.draw cv (partIconKey p) (10.0 + tw + 2.0) (ty - 7.0) 14.0
  Ref.write false env.mapDirty

drawMaps :: Env -> Effect Unit
drawMaps env = do
  ms <- Ref.read env.maps
  case { h: A.find (\m -> m.kind == "h") ms, v: A.find (\m -> m.kind == "v") ms } of
    { h: Just mh, v: Just mv } -> do
      dh <- fitMap mh
      dv <- fitMap mv
      dirty <- Ref.read env.mapDirty
      when dirty $ drawMapBases env mh mv
      st <- Ref.read env.st
      v <- getView env
      pt <- Ref.read env.playTick
      contentW <- D.offsetWidth env.inner
      contentH <- D.offsetHeight env.inner
      cw <- D.clientWidth env.scroller
      ch <- D.clientHeight env.scroller
      let
        parts = st.score.parts
        np = A.length parts
      -- 横
      let c = mh.ctx
      C.setTransform c 1.0 0.0 0.0 1.0 0.0 0.0
      C.drawCanvas c mh.base 0.0 0.0
      C.setTransform c dh.dpr 0.0 0.0 dh.dpr 0.0 0.0
      let
        x0 = (v.sl / contentW) * dh.w
        w = max 6.0 ((cw / contentW) * dh.w)
        band = (dh.h - 4.0) / toN (max 1 np)
        firstRow = clampI 0 (max 0 (np - 1)) (Int.floor (v.sTop / staffH))
        lastRow = clampI firstRow (max 0 (np - 1)) (Int.floor ((v.sTop + ch - header) / staffH))
      C.setFill c "rgba(31, 41, 51, 0.10)" -- 見えていない部分を少し暗く
      C.fillRect c 0.0 0.0 x0 dh.h
      C.fillRect c (x0 + w) 0.0 dh.w dh.h
      C.setFill c "rgba(13, 148, 136, 0.10)"
      C.fillRect c x0 (2.0 + toN firstRow * band) w (toN (lastRow - firstRow + 1) * band)
      C.setStroke c colSel
      C.setLineWidth c 2.0
      C.strokeRect c (x0 + 1.0) 1.0 (w - 2.0) (dh.h - 2.0)
      for_ pt \t -> do
        C.setFill c colPlay
        C.fillRect c (((v.gutter + t * v.ppt) / contentW) * dh.w - 1.0) 0.0 2.0 dh.h
      -- 縦
      let c2 = mv.ctx
      C.setTransform c2 1.0 0.0 0.0 1.0 0.0 0.0
      C.drawCanvas c2 mv.base 0.0 0.0
      C.setTransform c2 dv.dpr 0.0 0.0 dv.dpr 0.0 0.0
      when (st.cur < np) do
        let
          y0 = (header + toN st.cur * staffH) / contentH * dv.h
          hgt = staffH / contentH * dv.h
        C.setFill c2 "rgba(13, 148, 136, 0.12)"
        C.fillRect c2 5.0 y0 (dv.w - 5.0) (hgt - 1.0)
      let
        y0 = (v.sTop / contentH) * dv.h
        hh = max 6.0 ((ch / contentH) * dv.h)
      C.setFill c2 "rgba(31, 41, 51, 0.10)"
      C.fillRect c2 0.0 0.0 dv.w y0
      C.fillRect c2 0.0 (y0 + hh) dv.w dv.h
      C.setStroke c2 colSel
      C.setLineWidth c2 2.0
      C.strokeRect c2 1.0 (y0 + 1.0) (dv.w - 2.0) (hh - 2.0)
    _ -> pure unit

-- | パートの見出し: [トラック名] アイコン @番号 音色名
drawPartLabel :: Env -> C.Ctx -> St -> View -> Int -> Effect Unit
drawPartLabel env c st v r = for_ (A.index st.score.parts r) \p -> do
  pname <- env.api.patchName p.patch
  let
    top = rowTop v r
    y = top + 4.0
    h = 25.0
    label = if p.rhythm then "ドラム" else "@" <> show p.patch <> "  " <> pname
    isCur = r == st.cur
  C.setFont c "bold 13px system-ui, sans-serif"
  nw <- C.measureText c p.name
  let chipW = max 28.0 (nw + 12.0)
  C.setFont c "13px system-ui, sans-serif"
  textW <- C.measureText c label
  let w = chipW + 8.0 + (h - 4.0) + 7.0 + textW + 10.0
  C.setFill c (if isCur then "rgba(227, 244, 242, 0.92)" else "rgba(255, 255, 255, 0.88)")
  roundRect c 4.0 y w h 6.0
  C.fill c
  C.setStroke c (if isCur then "rgba(13, 148, 136, 0.5)" else "rgba(0, 0, 0, 0.10)")
  C.setLineWidth c 1.0
  roundRect c 4.5 (y + 0.5) (w - 1.0) (h - 1.0) 6.0
  C.stroke c
  C.setFill c (trackColor p.name)
  roundRect c 7.0 (y + 3.0) chipW (h - 6.0) 4.0
  C.fill c
  C.setFill c "#0e1117"
  C.setFont c "bold 13px system-ui, sans-serif"
  C.setTextAlign c "center"
  C.setTextBaseline c "middle"
  C.fillText c p.name (7.0 + chipW / 2.0) (y + h / 2.0 + 0.5)
  let ix = 7.0 + chipW + 8.0
  Icons.draw c (partIconKey p) ix (y + 2.0) (h - 4.0)
  C.setTextAlign c "left"
  C.setFill c "#2d3748"
  C.setFont c "13px system-ui, sans-serif"
  C.fillText c label (ix + (h - 4.0) + 7.0) (y + h / 2.0 + 0.5)

roundRect :: C.Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
roundRect c x y w h rad = do
  C.beginPath c
  C.moveTo c (x + rad) y
  C.arcTo c (x + w) y (x + w) (y + h) rad
  C.arcTo c (x + w) (y + h) x (y + h) rad
  C.arcTo c x (y + h) x y rad
  C.arcTo c x y (x + w) y rad
  C.closePath c

lowerBound :: Array SNote -> Number -> Int
lowerBound notes tick = go 0 (A.length notes)
  where
  go lo hi
    | lo >= hi = lo
    | otherwise =
        let m = (lo + hi) / 2
        in case A.index notes m of
          Just n | n.tick < tick -> go (m + 1) hi
          _ -> go lo m

drawPartRow :: Env -> St -> View -> Int -> Number -> Number -> Number -> Number -> Effect Unit
drawPartRow env st v r t0 t1 bar end = for_ (A.index st.score.parts r) \p -> do
  hv <- Ref.read env.hover
  dr <- Ref.read env.drag
  let
    c = env.ctx
    top = rowTop v r
    sb = staffBottom v r
    isCur = r == st.cur
    k = curKeyOf st.score
    notes = p.notes
    nn = A.length notes
  when isCur do
    C.setFill c colCurRow
    C.fillRect c v.gutter top v.w staffH
  -- 五線
  let xEnd = min v.w (xOf v (ceilN (end / bar) * bar))
  C.setFill c colLine
  forE 0 5 \i -> C.fillRect c v.gutter (sb - toN i * ls) (max 0.0 (xEnd - v.gutter)) 1.0
  C.setFill c "rgba(163, 171, 183, 0.35)"
  forE 0 5 \i -> C.fillRect c (max v.gutter xEnd) (sb - toN i * ls) v.w 1.0
  -- 区切り線
  C.setFill c "rgba(0, 0, 0, 0.07)"
  C.fillRect c v.gutter (top + staffH - 1.0) v.w 1.0
  -- t0 より前から鳴っている音符も拾う
  let firstBar = Int.floor (t0 / bar)
  jRef <- Ref.new (lowerBound notes (toN firstBar * bar - whole * 4.0))
  let lastBar = Int.ceil (t1 / bar)
  forE firstBar (lastBar + 1) \b -> do
    let
      b0 = toN b * bar
      b1 = b0 + bar
    when (b0 < t1) do
      -- 小節線
      C.setFill c colBar
      when (b0 > 0.0) $ C.fillRect c (N.round (xOf v b0)) (sb - 4.0 * ls) 1.0 (4.0 * ls + 1.0)
      unless (b0 >= end && not (A.any (\n -> n.tick >= b0 && n.tick < b1) notes)) do
        j0 <- Ref.read jRef
        let
          skip j = case A.index notes j of
            Just n | n.tick + n.len <= b0 -> skip (j + 1)
            _ -> j
          j = skip j0
          collectBar kk acc
            | kk >= nn = acc
            | otherwise = case A.index notes kk of
                Just n | n.tick < b1 -> collectBar (kk + 1) (if n.tick + n.len > b0 then A.snoc acc n else acc)
                _ -> acc
          inBar = collectBar j []
          items = if p.rhythm then drumItems st p inBar b0 b1 isCur else melodyItems st k p inBar b0 b1 isCur
        Ref.write j jRef
        drawItems c st v r items b0 b1 p.rhythm
  -- 曲の終わりの終止線
  when (end > 0.0) do
    let xe = N.round (xOf v (ceilN (end / bar) * bar))
    C.setFill c colNote
    C.fillRect c (xe - 4.0) (sb - 4.0 * ls) 1.0 (4.0 * ls + 1.0)
    C.fillRect c (xe - 1.0) (sb - 4.0 * ls) 3.0 (4.0 * ls + 1.0)
  -- 入力位置の予告 (半透明の符頭)
  case hv of
    Just h | h.row == r && st.mode == "input" && isNothing dr -> do
      let
        pos = if p.rhythm then drumPos h.value else (SM.spell h.value k).d - clefRef (clefOf p)
        x = xOf v h.tick + headOff
        y = yOfPos v r pos
      ledger c v x r pos pos colGhost false false
      C.setFill c colGhost
      C.setStroke c colGhost
      if p.rhythm then drumHead c x y (drumHeadOf (drumChar h.value)) colGhost false
      else noteHead c x y (if st.baseLen >= 96.0 then "hollow" else "filled")
      C.setFont c "10px system-ui, sans-serif"
      C.setTextBaseline c "middle"
      C.fillText c (if p.rhythm then at "" h.value drumJa else noteLabel k h.value <> (if h.join then " (和音)" else "")) (x + 9.0) (y - 8.0)
    _ -> pure unit

-- 1 小節分の描画要素 (休符、または和音・単音)
type Head = { pos :: Int, kind :: String, color :: String, acc :: String, id :: Int }

type Item =
  { rest :: Boolean
  , s :: Number
  , e :: Number
  , t :: Number
  , sh :: Shape
  , heads :: Array Head
  , tieIn :: Boolean
  , tieOut :: Boolean
  , tieTo :: Maybe Number
  , color :: String
  , stemUp :: Maybe Boolean
  }

restItem :: Number -> Number -> Item
restItem s e = { rest: true, s, e, t: s, sh: shape3, heads: [], tieIn: false, tieOut: false, tieTo: Nothing, color: colRest, stemUp: Nothing }

headColor :: St -> Boolean -> SNote -> String
headColor st isCur n = if Set.member n.id st.sel && isCur then colSel else if isCur then colNote else colOther

type Group = { tick :: Number, len :: Number, notes :: Array SNote }

groupByTick :: Array SNote -> Array Group
groupByTick = foldl step []
  where
  step gs n = case A.last gs of
    Just g | g.tick == n.tick -> fromMaybe gs (A.modifyAt (A.length gs - 1) (\x -> x { notes = A.snoc x.notes n, len = max x.len n.len }) gs)
    _ -> A.snoc gs { tick: n.tick, len: n.len, notes: [ n ] }

melodyItems :: St -> Int -> Part -> Array SNote -> Number -> Number -> Boolean -> Array Item
melodyItems st k p inBar b0 b1 isCur =
  let
    ref = clefRef (clefOf p)
    ka = SM.keyAccs k
    color = if isCur then colNote else colOther
    step acc g =
      let
        s = max g.tick b0
        e = min (g.tick + g.len) b1
      in
        if s < acc.pos0 then acc
        else
          let
            items1 = if s > acc.pos0 then A.snoc acc.items (restItem acc.pos0 s) else acc.items
            -- 全音階番号 → この小節で今効いている変化
            hr = foldl
              ( \hacc n ->
                  let
                    sp = SM.spell n.note k
                    prev = fromMaybe (at 0 (modP sp.d 7) ka) (Map.lookup sp.d hacc.accState)
                    accS =
                      if n.tick >= b0 && sp.acc /= prev then (if sp.acc > 0 then "♯" else if sp.acc < 0 then "♭" else "♮")
                      else ""
                    st2 = if n.tick >= b0 then Map.insert sp.d sp.acc hacc.accState else hacc.accState
                  in
                    { accState: st2, heads: A.snoc hacc.heads { pos: sp.d - ref, kind: "n", color: headColor st isCur n, acc: accS, id: n.id } }
              )
              { accState: acc.accState, heads: [] }
              g.notes
            shs = shapesOf (e - s)
            nsh = A.length shs
            mk = foldl
              ( \macc sh ->
                  let
                    si = macc.si
                    last = si == nsh - 1
                  in
                    { si: si + 1
                    , t: macc.t + sh.ticks
                    , items: A.snoc macc.items
                        { rest: false
                        , s: macc.t
                        , e: macc.t + sh.ticks
                        , t: macc.t
                        , sh
                        , heads: if si == 0 then hr.heads else map (_ { acc = "" }) hr.heads
                        , tieIn: si == 0 && g.tick < b0
                        , tieOut: not last || g.tick + g.len > b1
                        , tieTo: if last then Nothing else Just (macc.t + sh.ticks)
                        , color
                        , stemUp: Nothing
                        }
                    }
              )
              { si: 0, t: s, items: items1 }
              shs
          in
            { pos0: e, items: mk.items, accState: hr.accState }
    r = foldl step { pos0: b0, items: [], accState: Map.empty } (groupByTick inBar)
  in
    if r.pos0 < b1 then A.snoc r.items (restItem r.pos0 b1) else r.items

drumItems :: St -> Part -> Array SNote -> Number -> Number -> Boolean -> Array Item
drumItems st _ inBar b0 b1 isCur =
  let
    groups = groupByTick (A.filter (\n -> n.tick >= b0) inBar)
    color = if isCur then colNote else colOther
    step acc (Tuple gi g) =
      if g.tick < acc.pos0 then acc
      else
        let
          items1 = if g.tick > acc.pos0 then A.snoc acc.items (restItem acc.pos0 g.tick) else acc.items
          next = maybe b1 _.tick (A.index groups (gi + 1))
          len = min (fromMaybe 0.0 (maximum (map _.len g.notes))) (min (next - g.tick) (b1 - g.tick))
          sh = fromMaybe shape3 (A.head (shapesOf len))
          it =
            { rest: false, s: g.tick, e: g.tick + sh.ticks, t: g.tick, sh, color, stemUp: Just true
            , heads: g.notes <#> \h -> { pos: drumPos h.drum, kind: drumHeadOf (drumChar h.drum), color: headColor st isCur h, acc: "", id: h.id }
            , tieIn: false, tieOut: false, tieTo: Nothing
            }
        in
          { pos0: g.tick + sh.ticks, items: A.snoc items1 it }
    r = foldl step { pos0: b0, items: [] } (A.mapWithIndex Tuple groups)
  in
    if r.pos0 < b1 then A.snoc r.items (restItem r.pos0 b1) else r.items

-- | 連桁でつなぐ単位 (拍)
beamUnit :: Score -> Number
beamUnit s
  | s.meter.den == 8 && s.meter.num `mod` 3 == 0 && s.meter.num > 3 = tpq * 1.5 -- 6/8 などは付点 4 分ごと
  | s.meter.den == 8 = barTicks s
  | otherwise = tpq

type BeamGroup = { beat :: Int, tri :: Boolean, idx :: Array Int }

type Geo = { stemX :: Number, yFar :: Number, yNear :: Number }

midOf :: Item -> Number
midOf it = toN (fromMaybe 0 (minimum (map _.pos it.heads)) + fromMaybe 0 (maximum (map _.pos it.heads))) / 2.0

drawItems :: C.Ctx -> St -> View -> Int -> Array Item -> Number -> Number -> Boolean -> Effect Unit
drawItems c st v r items b0 b1 rhythm = case items of
  [ it ] | it.rest && it.s == b0 && it.e == b1 -> do
    -- 小節全体の休符
    C.setFill c colRest
    C.fillRect c ((xOf v b0 + xOf v b1) / 2.0 - 5.0) (yOfPos v r 6) 10.0 (ls / 2.0)
  _ -> do
    let
      unit = beamUnit st.score
      -- 連桁のグループを作る
      gstep acc (Tuple i it) =
        if it.rest || it.sh.typ < 8 then acc { open = false }
        else
          let beat = Int.floor ((it.t - b0) / unit)
          in case A.last acc.groups of
            Just g | acc.open && g.beat == beat && g.tri == it.sh.tri ->
              acc { groups = fromMaybe acc.groups (A.modifyAt (A.length acc.groups - 1) (\x -> x { idx = A.snoc x.idx i }) acc.groups) }
            _ -> { open: true, groups: A.snoc acc.groups { beat, tri: it.sh.tri, idx: [ i ] } }
      groups = A.filter (\g -> A.length g.idx > 1) (foldl gstep { open: false, groups: [] } (A.mapWithIndex Tuple items)).groups
      itemAt i = A.index items i
      -- 符頭の向き (符尾の向き) を決める
      groupUp g = rhythm || (sum (A.mapMaybe (map midOf <<< itemAt) g.idx) / toN (A.length g.idx)) < 4.0
      beamOf = Map.fromFoldable (A.concat (A.mapWithIndex (\gi g -> map (\i -> Tuple i gi) g.idx) groups))
      upOf i it = case Map.lookup i beamOf >>= A.index groups of
        Just g -> groupUp g
        Nothing -> fromMaybe (midOf it < 4.0) it.stemUp
    -- 符頭・休符を描く
    geos <- A.foldM
      ( \acc (Tuple i it) ->
          if it.rest then do
            drawRests c v r it.s it.e
            pure acc
          else do
            g <- drawChord c v r it (upOf i it) (Map.member i beamOf) b1
            pure (Map.insert i g acc)
      )
      Map.empty
      (A.mapWithIndex Tuple items)
    -- 連桁
    for_ groups \g ->
      drawBeam c (A.mapMaybe (\i -> (\it geo -> { it, geo }) <$> itemAt i <*> Map.lookup i geos) g.idx) (groupUp g) g.tri

-- | 和音 (または単音) の符頭・臨時記号・加線・付点・タイ・符尾 (連桁でなければ旗も)
drawChord :: C.Ctx -> View -> Int -> Item -> Boolean -> Boolean -> Number -> Effect Geo
drawChord c v r it up beamed b1 = do
  let
    x = xOf v it.t + headOff
    sh = it.sh
    hs0 = A.sortWith _.pos it.heads
    n = A.length hs0
    posAt i = maybe 0 _.pos (A.index hs0 i)
    -- 2 度でぶつかる符頭を符尾の反対側にずらす
    dxs =
      if up then
        foldl (\acc i -> A.snoc acc (if i > 0 && posAt i - posAt (i - 1) == 1 && at 0.0 (i - 1) acc == 0.0 then 8.6 else 0.0)) [] (A.range 0 (n - 1))
      else
        A.reverse (foldl (\acc i -> A.snoc acc (if i < n - 1 && posAt (i + 1) - posAt i == 1 && fromMaybe 0.0 (A.last acc) == 0.0 then -8.6 else 0.0)) [] (A.reverse (A.range 0 (n - 1))))
    hs = A.zipWith (\h dx -> { h, dx }) hs0 dxs
    minPos = posAt 0
    maxPos = posAt (n - 1)
    hollow = sh.typ <= 2
    maxDx = max 0.0 (fromMaybe 0.0 (maximum dxs))
    leftMost = min 0.0 (fromMaybe 0.0 (minimum dxs))
  ledger c v x r minPos maxPos colBar (A.any (_ > 0.0) dxs) (A.any (_ < 0.0) dxs)
  foreachE hs \{ h, dx } -> do
    let y = yOfPos v r h.pos
    C.setFill c h.color
    C.setStroke c h.color
    if h.kind == "n" then noteHead c (x + dx) y (if sh.typ == 1 then "whole" else if hollow then "hollow" else "filled")
    else drumHead c (x + dx) y h.kind h.color hollow
    when (sh.dots > 0) $ dot c (x + 8.5 + maxDx) (y - (if modP h.pos 2 == 0 then ls / 2.0 else 0.0)) h.color
  -- 臨時記号 (近いものは列をずらす)
  C.setFont c (fmtNum (ls * 2.2) <> "px " <> glyphFont)
  C.setTextAlign c "right"
  C.setTextBaseline c "middle"
  colsRef <- Ref.new ([] :: Array (Array Int))
  foreachE (A.reverse (A.filter (\q -> q.h.acc /= "") hs)) \{ h } -> do
    cols <- Ref.read colsRef
    let
      findCol ci = case A.index cols ci of
        Just col | A.any (\q -> (if q - h.pos < 0 then h.pos - q else q - h.pos) < 6) col -> findCol (ci + 1)
        _ -> ci
      ci = findCol 0
    Ref.write (if ci < A.length cols then fromMaybe cols (A.modifyAt ci (_ `A.snoc` h.pos) cols) else A.snoc cols [ h.pos ]) colsRef
    C.setFill c h.color
    let ax = x - 5.5 + leftMost - toN ci * 8.0
    if h.acc == "♮" then natural c ax (yOfPos v r h.pos) h.color
    else C.fillText c h.acc ax (yOfPos v r h.pos + (if h.acc == "♭" then -1.5 else 0.5))
  C.setTextAlign c "left"
  -- タイ
  when it.tieOut do
    let x2 = maybe (xOf v b1 + 4.0) (\t -> xOf v t + headOff) it.tieTo
    foreachE hs0 \h -> tie c x x2 (yOfPos v r h.pos) h.color up
  when it.tieIn $ foreachE hs0 \h -> tie c (xOf v (max 0.0 (it.t - 1.0)) - 6.0) x (yOfPos v r h.pos) h.color up
  -- 符尾
  let
    stemX = if up then x + 3.9 else x - 4.3
    yFar = yOfPos v r (if up then minPos else maxPos) -- 符尾の根元 (連桁から遠い符頭)
    yNear = yOfPos v r (if up then maxPos else minPos) -- 連桁に近い符頭
  when (sh.typ >= 2 && not beamed) do
    C.setFill c it.color
    let y2 = if up then yNear - 3.5 * ls else yNear + 3.5 * ls
    C.fillRect c stemX (min yFar y2) 1.2 (N.abs (y2 - yFar))
    flags c (stemX + 0.6) y2 sh.typ (if up then 1.0 else -1.0) it.color
    when sh.tri $ tri c x (if up then y2 - 7.0 else y2 + 8.0) it.color
  pure { stemX, yFar, yNear }

drawBeam :: C.Ctx -> Array { it :: Item, geo :: Geo } -> Boolean -> Boolean -> Effect Unit
drawBeam c its up triG = case { first: A.head its, last: A.last its } of
  { first: Just first, last: Just last } -> do
    let
      dir = if up then -1.0 else 1.0
      x0 = first.geo.stemX
      x1 = last.geo.stemX
      ya = first.geo.yNear + dir * 3.3 * ls
      yb0 = last.geo.yNear + dir * 3.3 * ls
      -- 傾きは最大でも線 1 本分
      yb = if N.abs (yb0 - ya) > ls then ya + N.sign (yb0 - ya) * ls else yb0
      lineY x = if x1 == x0 then ya else ya + ((yb - ya) * (x - x0)) / (x1 - x0)
      -- どの符尾も短くなりすぎないように全体をずらす
      shift = foldl
        ( \sft q ->
            let
              need = q.geo.yNear + dir * 2.6 * ls
              y = lineY q.geo.stemX
            in
              if up then min sft (need - y) else max sft (need - y)
        )
        0.0
        its
      yY x = lineY x + shift
      th = 3.2
      gap = 5.0
      bar xa xb level = do
        let
          off = -dir * toN level * gap
          ya2 = yY xa + off
          yb2 = yY xb + off
        C.beginPath c
        C.moveTo c xa ya2
        C.lineTo c (xb + 1.2) yb2
        C.lineTo c (xb + 1.2) (yb2 - dir * th)
        C.lineTo c xa (ya2 - dir * th)
        C.closePath c
        C.fill c
      levels q = max 1 (log2i q.it.sh.typ - 2)
      lv = map levels its
      nIt = A.length its
      maxL = fromMaybe 1 (maximum lv)
      stemXAt i = maybe 0.0 (_.geo.stemX) (A.index its i)
    C.setFill c first.it.color
    foreachE its \q -> do
      let y = yY q.geo.stemX
      C.fillRect c q.geo.stemX (min q.geo.yFar y) 1.2 (N.abs (y - q.geo.yFar))
    bar x0 x1 0
    forE 2 (maxL + 1) \l -> forE 0 nIt \i -> when (at 0 i lv >= l) do
      if i + 1 < nIt && at 0 (i + 1) lv >= l then bar (stemXAt i) (stemXAt (i + 1)) (l - 1)
      else unless (i > 0 && at 0 (i - 1) lv >= l) do
        -- 部分連桁
        if i == 0 then bar (stemXAt i) (stemXAt i + 7.0) (l - 1)
        else bar (stemXAt i - 7.0) (stemXAt i) (l - 1)
    when triG $ tri c ((x0 + x1) / 2.0) (yY ((x0 + x1) / 2.0) + (if up then -8.0 else 9.0)) first.it.color
  _ -> pure unit

drawRests :: C.Ctx -> View -> Int -> Number -> Number -> Effect Unit
drawRests c v r s e = void $ A.foldM (\t sh -> do
  restGlyph c v (xOf v t + headOff - 3.0) r sh
  pure (t + sh.ticks)) s (shapesOf (e - s))

restGlyph :: C.Ctx -> View -> Number -> Int -> Shape -> Effect Unit
restGlyph c v x r sh = do
  let ymid = yOfPos v r 4
  C.setFill c colRest
  C.setStroke c colRest
  C.setLineWidth c 1.6
  if sh.typ == 1 then C.fillRect c (x - 1.0) (yOfPos v r 6) 9.0 (ls / 2.0)
  else if sh.typ == 2 then C.fillRect c (x - 1.0) (ymid - ls / 2.0) 9.0 (ls / 2.0)
  else if sh.typ == 4 then do
    C.beginPath c
    C.moveTo c (x + 1.0) (ymid - ls * 1.5)
    C.lineTo c (x + 5.0) (ymid - ls * 0.7)
    C.lineTo c (x + 1.5) ymid
    C.lineTo c (x + 5.0) (ymid + ls * 0.7)
    C.quadTo c x (ymid + ls * 0.4) (x + 3.0) (ymid + ls * 1.4)
    C.stroke c
  else do
    let k = log2i sh.typ - 2 -- 8 分 = 1, 16 分 = 2 …
    C.beginPath c
    C.moveTo c (x + 6.0) (ymid - ls + 1.0)
    C.lineTo c (x + 2.0) (ymid + ls * (if k > 1 then 1.5 else 1.0))
    C.stroke c
    forE 0 k \i -> do
      C.beginPath c
      C.arc c (x + 2.0 - toN i) (ymid - ls + 2.0 + toN i * ls * 0.9) 1.8 0.0 (N.pi * 2.0)
      C.fill c
  when (sh.dots > 0) $ dot c (x + 10.0) (ymid - ls / 2.0) colRest
  when sh.tri $ tri c x (yOfPos v r 10) colRest
  C.setLineWidth c 1.0

noteHead :: C.Ctx -> Number -> Number -> String -> Effect Unit
noteHead c x y kind = do
  C.beginPath c
  C.ellipse c x y (if kind == "whole" then 5.2 else 4.4) 3.3 (if kind == "whole" then 0.0 else -0.35)
  if kind == "filled" then C.fill c
  else do
    C.setLineWidth c (if kind == "whole" then 1.8 else 1.4)
    C.stroke c
    C.setLineWidth c 1.0

drumHead :: C.Ctx -> Number -> Number -> String -> String -> Boolean -> Effect Unit
drumHead c x y kind color hollow = do
  C.setFill c color
  C.setStroke c color
  C.setLineWidth c 1.5
  case kind of
    "n" -> noteHead c x y (if hollow then "hollow" else "filled")
    "d" -> do
      C.beginPath c
      C.moveTo c x (y - 4.0)
      C.lineTo c (x + 4.0) y
      C.lineTo c x (y + 4.0)
      C.lineTo c (x - 4.0) y
      C.closePath c
      if hollow then C.stroke c else C.fill c
    "t" -> do
      C.beginPath c
      C.moveTo c x (y - 4.0)
      C.lineTo c (x + 4.2) (y + 3.4)
      C.lineTo c (x - 4.2) (y + 3.4)
      C.closePath c
      if hollow then C.stroke c else C.fill c
    _ -> do
      C.beginPath c
      C.moveTo c (x - 3.5) (y - 3.5)
      C.lineTo c (x + 3.5) (y + 3.5)
      C.moveTo c (x + 3.5) (y - 3.5)
      C.lineTo c (x - 3.5) (y + 3.5)
      C.stroke c
      when (kind == "xo") do
        C.beginPath c
        C.arc c x (y - 9.0) 2.6 0.0 (N.pi * 2.0)
        C.setLineWidth c 1.0
        C.stroke c
  C.setLineWidth c 1.0

-- | 加線 (五線の外の音のための短い線)
ledger :: C.Ctx -> View -> Number -> Int -> Int -> Int -> String -> Boolean -> Boolean -> Effect Unit
ledger c v x r minPos maxPos color right left = do
  C.setFill c color
  let
    x0 = x - 7.0 - (if left then 8.6 else 0.0)
    w = 14.0 + (if left then 8.6 else 0.0) + (if right then 8.6 else 0.0)
  when (minPos <= -2) $ forE 1 (divF (-minPos) 2 + 1) \i -> C.fillRect c x0 (yOfPos v r (-2 * i)) w 1.0
  when (maxPos >= 10) $ forE 5 (divF maxPos 2 + 1) \i -> C.fillRect c x0 (yOfPos v r (2 * i)) w 1.0

flags :: C.Ctx -> Number -> Number -> Int -> Number -> String -> Effect Unit
flags c x y typ dir color = do
  let n = if typ >= 8 then log2i typ - 2 else 0
  C.setStroke c color
  C.setLineWidth c 1.6
  forE 0 n \i -> do
    let yy = y + dir * toN i * 5.0
    C.beginPath c
    C.moveTo c x yy
    C.bezierTo c (x + 1.0) (yy + dir * 5.0) (x + 8.0) (yy + dir * 6.0) (x + 6.0) (yy + dir * 13.0)
    C.stroke c
  C.setLineWidth c 1.0

-- | ナチュラル (文字だと小さく細いので線で描く)。xr は右端、y は音の高さ
natural :: C.Ctx -> Number -> Number -> String -> Effect Unit
natural c xr y color = do
  let
    w = 6.4
    xl = xr - w
    s = 0.48 * ls
    d = 1.2
    t = 2.5
    l = 1.8 * ls
  C.setFill c color
  C.fillRect c (xl - 0.6) (y - l) 1.5 (l + s + d + t / 2.0) -- 左の縦線 (上へ長い)
  C.fillRect c (xr - 0.9) (y - s - d - t / 2.0) 1.5 (l + s + d + t / 2.0) -- 右の縦線 (下へ長い)
  for_ [ y - s, y + s ] \yy -> do -- 右上がりの太い横線 2 本
    C.beginPath c
    C.moveTo c xl (yy + d - t / 2.0)
    C.lineTo c xr (yy - d - t / 2.0)
    C.lineTo c xr (yy - d + t / 2.0)
    C.lineTo c xl (yy + d + t / 2.0)
    C.closePath c
    C.fill c

dot :: C.Ctx -> Number -> Number -> String -> Effect Unit
dot c x y color = do
  C.setFill c color
  C.beginPath c
  C.arc c x y 1.6 0.0 (N.pi * 2.0)
  C.fill c

tri :: C.Ctx -> Number -> Number -> String -> Effect Unit
tri c x y color = do
  C.setFill c color
  C.setFont c "italic 9px serif"
  C.setTextAlign c "center"
  C.setTextBaseline c "middle"
  C.fillText c "3" x y
  C.setTextAlign c "left"

tie :: C.Ctx -> Number -> Number -> Number -> String -> Boolean -> Effect Unit
tie c x1 x2 y color stemUp = unless (x2 - x1 < 4.0) do
  let
    up = not stemUp -- 符尾と反対側
    yy = y + (if up then -5.0 else 5.0)
    h = min 7.0 ((x2 - x1) / 5.0 + 2.0)
  C.setStroke c color
  C.setLineWidth c 1.2
  C.beginPath c
  C.moveTo c (x1 + 3.0) yy
  C.quadTo c ((x1 + x2) / 2.0) (yy + (if up then -h else h)) (x2 - 3.0) yy
  C.stroke c
  C.setLineWidth c 1.0

-- ================================================================== マウス・タッチ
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

snapTick :: St -> Number -> Number
snapTick st raw =
  let
    len = curLen st
    g = if st.triplet then len else min len (tpq / 4.0)
  in
    max 0.0 (N.round (raw / g) * g)

posAt :: View -> Int -> Number -> Int
posAt v row y = truncI (N.round ((staffBottom v row - y) / (ls / 2.0)))

nearestDrum :: Int -> Boolean -> Int
nearestDrum pos alt =
  (foldl (\acc i ->
    let d = let q = drumPos i - pos in if q < 0 then -q else q
    in if d < acc.bd || (d == acc.bd && alt) then { best: i, bd: d } else acc) { best: 0, bd: 99 } (A.range 0 (SCU.length Mml.drums - 1))).best

valueAt :: View -> Int -> Part -> Int -> Number -> Boolean -> Int
valueAt v k p row y alt =
  let pos = posAt v row y
  in if p.rhythm then nearestDrum pos alt else clampI SM.noteMin SM.noteMax (keyedOf k (pos + clefRef (clefOf p)))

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
          dx = if x < hx then hx - x else if x <= max (hx + 6.0) xe then 0.0 else x - xe
          d = dx + dy * 2.0
        in
          if xe < x - 10.0 || dy > 5.0 || dx > 9.0 then acc
          else if d < acc.bd then { bd: d, best: Just n } else acc
    in
      (foldl step { bd: 1.0e9, best: Nothing } cand).best

-- | 和音にするか (和音モード、または Alt を押しながら)
joinWanted :: St -> Part -> Boolean -> Boolean
joinWanted st p alt = not p.rhythm && (st.chordMode || alt)

setCursorStyle :: Env -> String -> Effect Unit
setCursorStyle env s = D.setStyle env.canvas "cursor" s

onPointerDown :: Env -> D.Event -> Effect Unit
onPointerDown env ev
  | D.evPointerType ev == "touch" = onTouchDown env ev
  | D.evButton ev == 1 = pure unit
  | otherwise = do
      D.focus env.scroller
      l <- locate env ev
      v <- getView env
      st0 <- Ref.read env.st
      if l.x < v.gutter then -- パート名の帯: パート選択だけ
        when (l.row >= 0) $ selectPart env l.row false
      else if l.y < header then do -- 小節番号の帯: カーソル移動
        Ref.write st0 { cursor = snapTick st0 l.rawTick, sel = Set.empty } env.st
        render env
        updateStatus env
      else when (l.row >= 0) do
        when (l.row /= st0.cur) $ selectPart env l.row true
        st <- Ref.read env.st
        let
          p = curPart st
          hit = noteAt v st st.cur l.x l.y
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
                Ref.write st { sel = if Set.member h.id st.sel then Set.delete h.id st.sel else Set.insert h.id st.sel } env.st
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

dragMove :: Env -> Loc -> Effect Unit
dragMove env l = do
  md <- Ref.read env.drag
  for_ md \d0 -> do
    let
      dxPix = l.x - d0.x0
      dyPix = l.y - d0.y0
    unless (not d0.moved && N.abs dxPix < 4.0 && N.abs dyPix < 3.0) do
      unless d0.undoPushed $ pushUndo env
      st <- Ref.read env.st
      let
        p = curPart st
        k = curKeyOf st.score
        g = if st.triplet then curLen st else min (curLen st) (tpq / 4.0)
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

finishDrag :: Env -> Effect Unit
finishDrag env = do
  md <- Ref.read env.drag
  Ref.write Nothing env.drag
  for_ md \d ->
    if d.moved then do
      Ref.modify_ (\st -> modifyPart (SM.resolveOverlaps st.sel true) st) env.st
      changed env false
    else render env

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
                x >= x0 - 4.0 && x <= x1 + 4.0 && y >= y0 - 4.0 && y <= y1 + 4.0
          when (x1 - x0 > 3.0 || y1 - y0 > 3.0) $
            Ref.write st { sel = Set.union st.sel (Set.fromFoldable (map _.id (A.filter inside p.notes))) } env.st
          Ref.write Nothing env.rubber
          render env
          updateStatus env
        Nothing -> do
          dr <- Ref.read env.drag
          when (isJust dr) $ finishDrag env

-- ---- タッチ: 1 本指でスクロール、タップで入力・選択、選択中の音符をなぞって移動、2 本指で拡大縮小
hypot :: Number -> Number -> Number
hypot a b = N.sqrt (a * a + b * b)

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
          let mode = if t.mode == "pending" && hypot dx dy > 8.0 then "pan" else t.mode
          when (mode /= t.mode) $ Ref.write (Just t { mode = mode }) env.touch
          when (mode == "pan") do
            D.setScrollLeft env.scroller (t.sl - dx)
            D.setScrollTop env.scroller (t.st - dy)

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

tapAt :: Env -> Loc -> Effect Unit
tapAt env l = do
  v <- getView env
  st0 <- Ref.read env.st
  if l.x < v.gutter then when (l.row >= 0) $ selectPart env l.row false
  else if l.y < header then do
    Ref.write st0 { cursor = snapTick st0 l.rawTick, sel = Set.empty } env.st
    render env
    updateStatus env
  else when (l.row >= 0) do
    when (l.row /= st0.cur) $ selectPart env l.row true
    st <- Ref.read env.st
    let p = curPart st
    case noteAt v st st.cur l.x l.y of
      Just h -> do
        let
          sel =
            if st.mode == "select" then (if Set.member h.id st.sel then Set.delete h.id st.sel else Set.insert h.id st.sel)
            else Set.singleton h.id
        Ref.write st { sel = sel, cursor = h.tick } env.st
        preview env p h
      Nothing ->
        if st.mode == "input" then do
          insertNote env (snapTick st l.rawTick) (valueAt v (curKeyOf st.score) p st.cur l.y false) { join: joinWanted st p false, noUndo: false, keepCursor: false }
          changed env false
        else Ref.write st { sel = Set.empty, cursor = snapTick st l.rawTick } env.st
    render env
    updateStatus env

-- ================================================================== キーボード
letterKeys :: Map.Map String Int
letterKeys = Map.fromFoldable [ Tuple "KeyC" 0, Tuple "KeyD" 1, Tuple "KeyE" 2, Tuple "KeyF" 3, Tuple "KeyG" 4, Tuple "KeyA" 5, Tuple "KeyB" 6 ]

lenKeys :: Map.Map String Number
lenKeys = Map.fromFoldable
  [ Tuple "Digit1" 192.0, Tuple "Digit2" 96.0, Tuple "Digit3" 48.0, Tuple "Digit4" 24.0, Tuple "Digit5" 12.0, Tuple "Digit6" 6.0
  , Tuple "Numpad1" 192.0, Tuple "Numpad2" 96.0, Tuple "Numpad3" 48.0, Tuple "Numpad4" 24.0, Tuple "Numpad5" 12.0, Tuple "Numpad6" 6.0
  ]

lastPitchBefore :: Part -> Number -> Int
lastPitchBefore p tick =
  let
    -- 和音は一番下の音
    r = foldl (\acc n -> if n.tick >= tick || acc.stop then acc { stop = true } else if n.tick /= acc.lastTick then acc { last = Just n.note, lastTick = n.tick } else acc)
      { last: Nothing, lastTick: -1.0, stop: false }
      p.notes
  in
    fromMaybe (if clefOf p == "bass" then 48 else 60) r.last

onKeyDown :: Env -> D.Event -> Effect Unit
onKeyDown env e = when (D.isSameEl (D.evTarget e) env.scroller) do
  st <- Ref.read env.st
  let
    p = curPart st
    code = D.evCode e
    ctrl = D.evCtrl e
    shift = D.evShift e
    k = curKeyOf st.score
    letter = SCU.drop 3 code
    simple f = f *> pure true
  handled <-
    if ctrl && code == "KeyZ" then simple (if shift then redo env else undo env)
    else if ctrl && code == "KeyY" then simple (redo env)
    else if ctrl && code == "KeyC" then simple (copySel env false)
    else if ctrl && code == "KeyX" then simple (copySel env true)
    else if ctrl && code == "KeyV" then simple (paste env)
    else if ctrl && code == "KeyA" then simple do
      Ref.write st { sel = Set.fromFoldable (map _.id p.notes) } env.st
      render env
      updateStatus env
    else if ctrl && (code == "ArrowLeft" || code == "ArrowRight") then simple (shiftSel env ((if code == "ArrowLeft" then -1.0 else 1.0) * curLen st))
    else if ctrl then pure false
    else if code == "Space" then simple (togglePlay env)
    else if code == "Escape" then simple do
      pl <- env.api.isPlaying
      when pl env.api.stop
      Ref.write st { sel = Set.empty } env.st
      render env
      updateStatus env
    else if code == "KeyN" && not p.rhythm then simple (setMode env (if st.mode == "input" then "select" else "input")) -- リズムパートの N はタンバリン
    else if Map.member code lenKeys then simple (setBaseLen env (fromMaybe 24.0 (Map.lookup code lenKeys)))
    else if code == "Period" || code == "NumpadDecimal" then simple do
      Ref.write st { dotted = not st.dotted } env.st
      afterLenChange env
    else if code == "Slash" || code == "NumpadDivide" then simple do
      Ref.write st { triplet = not st.triplet } env.st
      afterLenChange env
    else if code == "Delete" then simple (void (deleteSelection env))
    else if code == "Backspace" then simple do
      d <- deleteSelection env
      unless d do
        for_ (findLast (\n -> n.tick < st.cursor) p.notes) \prev -> do
          pushUndo env
          Ref.write ((modifyPart (\q -> q { notes = A.filter (\n -> n.id /= prev.id) q.notes }) st) { cursor = prev.tick }) env.st
          changed env false
    else if code == "ArrowUp" || code == "ArrowDown" then simple (transposeSel env ((if code == "ArrowUp" then 1 else -1) * (if shift then 12 else 1)))
    else if code == "ArrowLeft" || code == "ArrowRight" then simple (moveCursor env (if code == "ArrowLeft" then -1.0 else 1.0))
    else if code == "Home" then simple do
      Ref.write st { cursor = 0.0 } env.st
      scrollToTick env 0.0
      render env
      updateStatus env
    else if code == "End" then simple do
      let c = songEnd st.score
      Ref.write st { cursor = c } env.st
      scrollToTick env c
      render env
      updateStatus env
    else if code == "KeyR" then simple (restInput env)
    else if p.rhythm && SCU.take 3 code == "Key" && SCU.length letter == 1 && isJust (S.indexOf (S.Pattern letter) Mml.drums) then simple do
      let
        di = fromMaybe 0 (S.indexOf (S.Pattern letter) Mml.drums)
        -- 同じ位置に続けて打つと重ねる (カーソルを戻して同時打ち)
        tick = if shift then max 0.0 (st.cursor - curLen st) else st.cursor
      insertNote env tick di { join: false, noUndo: false, keepCursor: false }
      when shift $ Ref.modify_ (\s -> s { cursor = tick + curLen s }) env.st
      changed env false
      scrollToTick env =<< _.cursor <$> Ref.read env.st
    else if not p.rhythm && code == "KeyH" then simple (toggleChord env)
    else if not p.rhythm && Map.member code letterKeys then simple do
      let
        l = fromMaybe 0 (Map.lookup code letterKeys)
        semi = at 0 l SM.naturalPC + at 0 l (SM.keyAccs k) + (if shift then 1 else 0) -- 調号どおり。Shift で半音上げる
        -- 和音入力: 直前の和音の一番上の音より上に重ねる
        prevTick = foldl (\m n -> if n.tick < st.cursor && n.tick > m then n.tick else m) (-1.0) p.notes
      if (st.chordMode || D.evAlt e) && prevTick >= 0.0 then do
        let
          top = fromMaybe 0 (maximum (map _.note (A.filter (\n -> n.tick == prevTick) p.notes)))
          m = A.find (_ > top) (map (\o -> (o + 1) * 12 + semi) (A.range 0 9))
        for_ m \mm -> when (mm <= SM.noteMax) do
          insertNote env prevTick mm { join: true, noUndo: false, keepCursor: true }
          changed env false
      else do
        let
          ref = lastPitchBefore p st.cursor
          cands = A.filter (\m -> m >= SM.noteMin && m <= SM.noteMax) (map (\o -> (o + 1) * 12 + semi) (A.range (-1) 9))
          dist m = let d = m - ref in if d < 0 then -d else d
          best = foldl (\b m -> case b of
            Nothing -> Just m
            Just x -> if dist m < dist x then Just m else b) Nothing cands
        for_ best \b -> do
          insertNote env st.cursor b { join: false, noUndo: false, keepCursor: false }
          changed env false
          scrollToTick env =<< _.cursor <$> Ref.read env.st
    else pure false
  when handled $ D.preventDefault e
  D.stopPropagation e -- 鍵盤の PC キー演奏に渡さない
  updateStatus env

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

scrollToTick :: Env -> Number -> Effect Unit
scrollToTick env tick = do
  v <- getView env
  let x = v.gutter + tick * v.ppt
  if x < v.sl + v.gutter + 20.0 then D.setScrollLeft env.scroller (max 0.0 (x - v.gutter - 60.0))
  else when (x > v.sl + v.w - 60.0) $ D.setScrollLeft env.scroller (x - v.gutter - 60.0)

-- ================================================================== 再生
togglePlay :: Env -> Effect Unit
togglePlay env = do
  pl <- env.api.isPlaying
  if pl then env.api.stop
  else playFrom env =<< _.cursor <$> Ref.read env.st

playFrom :: Env -> Number -> Effect Unit
playFrom env tick = do
  t <- Ref.read env.exportTimer
  when (t /= 0) $ flushExport env
  st <- Ref.read env.st
  env.api.play (SM.tickToSec st.score.tempos tick)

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
      when (x < v.sl + v.gutter || x > v.sl + v.w - 40.0) $ D.setScrollLeft env.scroller (x - v.gutter - 30.0)
    render env
  D.requestAnimationFrame \_ -> tickLoop env

-- ================================================================== パネル (パート一覧・設定・ツールバー)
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

partLabel :: Env -> Part -> Effect String
partLabel env p =
  if p.rhythm then pure "ドラム (リズム)"
  else do
    n <- env.api.patchName p.patch
    pure ("@" <> show p.patch <> " " <> n)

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

buildPatchSelect :: Env -> Effect Unit
buildPatchSelect env = do
  s <- D.qs "#scPatch"
  D.setHTML s ""
  forWithIndex_ (A.take 16 patchFamilies) \f fam -> do
    g <- D.addOptGroup s fam
    forE (f * 8) (f * 8 + 8) \i -> do
      n <- env.api.patchName i
      D.addOption g ("@" <> show i <> " " <> n) (show i)

refreshInspector :: Env -> Effect Unit
refreshInspector env = do
  st <- Ref.read env.st
  for_ (A.index st.score.parts st.cur) \p -> do
    s <- D.qs "#scPatch"
    D.setDisabled s p.rhythm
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
    dis "#scPartUp" (st.cur == 0)
    dis "#scPartDown" (st.cur >= A.length st.score.parts - 1)
    dis "#scPartDel" (A.length st.score.parts <= 1)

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

setMode :: Env -> String -> Effect Unit
setMode env m = do
  Ref.modify_ (_ { mode = m }) env.st
  Ref.write Nothing env.hover
  refreshToolbar env
  render env

toggleChord :: Env -> Effect Unit
toggleChord env = do
  Ref.modify_ (\st -> st { chordMode = not st.chordMode }) env.st
  Ref.write Nothing env.hover
  refreshToolbar env
  render env

setBaseLen :: Env -> Number -> Effect Unit
setBaseLen env l = do
  Ref.modify_ (_ { baseLen = l }) env.st
  afterLenChange env

afterLenChange :: Env -> Effect Unit
afterLenChange env = do
  Ref.modify_ (\st -> if st.baseLen == 192.0 && st.dotted then st { dotted = false } else st) env.st
  refreshToolbar env
  st <- Ref.read env.st
  if not (Set.isEmpty st.sel) then setLenOfSel env else render env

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

posText :: Score -> Number -> String
posText s tick =
  let
    bar = barTicks s
    beat = whole / toN s.meter.den
    b = floorN (tick / bar)
    inBar = tick - b * bar
    bt = floorN (inBar / beat)
    rest = inBar - bt * beat
  in
    show (truncI b + 1) <> "小節 " <> show (truncI bt + 1) <> "拍" <> (if rest /= 0.0 then "+" <> fmtNum rest else "")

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

nextPartName :: Score -> Maybe String
nextPartName s =
  let
    used = Set.fromFoldable (map _.name s.parts)
    letters = A.filter (_ /= "R") (map (\c -> SCU.slice c (c + 1) "ABCDEFGHIJKLMNOPQRSTUVWXYZ") (A.range 0 25))
    names = A.concatMap (\k -> map (\l -> if k == 0 then l else l <> show (k + 1)) letters) (A.range 0 9)
  in
    A.find (\n -> not (Set.member n used)) names

keyLabel :: Int -> String
keyLabel k = (if k > 0 then "♯" <> show k else if k < 0 then "♭" <> show (-k) else "♮") <> "  " <> SM.keyName k

setupPanel :: Env -> Effect Unit
setupPanel env = do
  buildPatchSelect env
  let refocus = D.focus env.scroller
  lens <- D.qsa "#scLens button"
  for_ lens \b -> D.on b "click" \_ -> do
    l <- D.getData b "len"
    setBaseLen env (fromMaybe 24.0 (N.fromString l))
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
  ks <- D.qs "#scKey"
  for_ (A.reverse (A.range (-7) 7)) \k -> D.addOption ks (keyLabel k) (show k)
  D.on ks "change" \_ -> do
    v <- D.getValue ks
    pushUndo env
    Ref.modify_ (\st -> st { score = st.score { key = Just (fromMaybe 0 (Int.fromString v)) } }) env.st
    changed env false
  D.on' "#scUndo" "click" (undo env)
  D.on' "#scRedo" "click" (redo env)
  D.on' "#scPlay" "click" (playFrom env =<< _.cursor <$> Ref.read env.st)
  D.on' "#scPlayTop" "click" (playFrom env 0.0)
  D.on' "#scStop" "click" env.api.stop
  meter <- D.qs "#scMeter"
  D.on meter "change" \_ -> do
    v <- D.getValue meter
    case map Int.fromString (S.split (S.Pattern "/") v) of
      [ Just n, Just d ] -> do
        pushUndo env
        Ref.modify_ (\st ->
          let
            bars = ceilN (st.score.endTick / barTicks st.score)
            s1 = st.score { meter = { num: n, den: d } }
          in
            st { score = s1 { endTick = max (barTicks s1 * bars) 1.0 } }) env.st
        changed env false
      _ -> pure unit
  tempoEl <- D.qs "#scTempo"
  D.on tempoEl "change" \_ -> do
    s <- D.getValue tempoEl
    let
      v0 = fromMaybe 0.0 (N.fromString (S.trim s))
      v = clampN 20.0 400.0 (if v0 == 0.0 || N.isNaN v0 then 120.0 else v0)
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
  D.on' "#scTempoAt" "click" do
    st <- Ref.read env.st
    let
      cursor = st.cursor
      ex = A.find (\t -> t.tick == cursor) st.score.tempos
      cur0 = case ex of
        Just t -> t.bpm
        Nothing -> maybe 120.0 _.bpm (findLast (\g -> g.tick <= cursor) (SM.tempoSegs st.score.tempos))
    ans <- D.prompt (posText st.score cursor <> " からのテンポ (BPM)。空欄でこの位置のテンポ変更を削除します。") (fmtNum cur0)
    for_ (toMaybe ans) \a -> do
      pushUndo env
      let
        ts1 = A.filter (\t -> t.tick /= cursor || cursor == 0.0) st.score.tempos
        ts2 = case parseNum a of
          Just v | S.trim a /= "" && v > 0.0 ->
            let bpm = clampN 20.0 400.0 v
            in case A.findIndex (\t -> t.tick == cursor) ts1 of
              Just i -> fromMaybe ts1 (A.modifyAt i (_ { bpm = bpm }) ts1)
              Nothing -> A.snoc ts1 { tick: cursor, bpm }
          _ -> ts1
      Ref.write st { score = st.score { tempos = A.sortWith _.tick ts2 } } env.st
      changed env false
  barsEl <- D.qs "#scBars"
  D.on barsEl "change" \_ -> do
    s <- D.getValue barsEl
    let
      n0 = maybe 0 (truncI <<< N.round) (N.fromString (S.trim s))
      n = clampI 1 999 (if n0 == 0 then 1 else n0)
    pushUndo env
    Ref.modify_ (\st -> st { score = st.score { endTick = toN n * barTicks st.score } }) env.st
    changed env false
  zoom <- D.qs "#scZoom"
  D.on zoom "input" \_ -> do
    v <- getView env
    z <- fromMaybe 1.0 <<< N.fromString <$> D.getValue zoom
    let center = (v.sl + v.w / 2.0 - v.gutter) / v.ppt
    Ref.write z env.ppt
    updateSize env
    D.setScrollLeft env.scroller (max 0.0 (center * z + v.gutter - v.w / 2.0))
    render env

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
  D.on' "#scAddDrum" "click" do
    st <- Ref.read env.st
    unless (A.any _.rhythm st.score.parts) do
      pushUndo env
      let parts = A.snoc st.score.parts (SM.newPart "R" true 0)
      Ref.write st { score = st.score { parts = parts }, cur = A.length parts - 1, sel = Set.empty } env.st
      changed env false
  D.on' "#scPartDel" "click" do
    st <- Ref.read env.st
    when (A.length st.score.parts > 1) do
      let p = curPart st
      ok <- if A.null p.notes then pure true else D.confirm ("パート " <> p.name <> " (" <> show (A.length p.notes) <> " 音) を削除します。よろしいですか?")
      when ok do
        pushUndo env
        let parts = fromMaybe st.score.parts (A.deleteAt st.cur st.score.parts)
        Ref.write st { score = st.score { parts = parts }, cur = clampI 0 (A.length parts - 1) st.cur, sel = Set.empty } env.st
        changed env false
  let
    movePart d = do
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
  D.on' "#scPartUp" "click" (movePart (-1))
  D.on' "#scPartDown" "click" (movePart 1)
  partField "#scPatch" "patch" ""
  partField "#scVol" "vol" "#scVolV"
  partField "#scPan" "pan" "#scPanV"
  partField "#scQ" "q" "#scQV"
  partField "#scClef" "clef" ""
  where
  partField id key fmtId = do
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
          "q" -> p { q = vn, notes = map (\n -> if n.q == vn then n { q = -1.0 } else n) p.notes }
          _ -> p { clef = sv }
      Ref.write (modifyPart (const p2) st) env.st
      when (key == "patch" && not p.rhythm && p.patch /= vi) $ env.api.previewNote vi (lastPitchBefore p st.cursor) 400 p.pan
      when (fmtId /= "") $ flip D.setText (if key == "q" then fmtNum vn else show vi) =<< D.qs fmtId
      changed env false
    D.on el "change" \_ -> Ref.write false pushed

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

foreign import setScoreGlobal :: Effect Score -> Effect Unit

init :: AppApi -> Effect Unit
init api = do
  canvas <- D.qs "#scCanvas"
  ctx <- C.getContext canvas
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
  drag <- Ref.new Nothing
  touches <- Ref.new Map.empty
  touch <- Ref.new Nothing
  maps <- Ref.new []
  mapDirty <- Ref.new true
  let
    env =
      { api, st, undoStack, redoStack, clip, nextId, exportTimer, lastExported, canvas, ctx, scroller, inner, ppt, viewW, viewH, dpr
      , hover, rubber, playTick, renderQueued, drag, touches, touch, maps, mapDirty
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
  fitCanvas env
  D.requestAnimationFrame \_ -> tickLoop env
  -- テスト用
  setScoreGlobal (_.score <$> Ref.read st)

findLast :: forall a. (a -> Boolean) -> Array a -> Maybe a
findLast f xs = A.find f (A.reverse xs)
