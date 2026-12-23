-- | 楽譜エディタの状態・定数・座標の計算などの共通部分
module Score.Editor.Base where

import Prelude

import Common (AppApi)
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as N
import Data.Set as Set
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Effect.Ref as Ref
import Mml as Mml
import Score.Model as SM
import Score.Model (Part, SNote, Score)
import Util (at, divF, modP, toN, truncI)
import Web.Canvas as C
import Web.Dom as D

-- | 1 四分音符のティック数 (Number 版)
tpq :: Number
tpq = toN Mml.tpq

-- | 全音符の長さ (ティック)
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
header = 36.0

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

-- | ドラム番号 → 打楽器用の 1 線譜の上の位置
drumPos :: Int -> Int
drumPos d = drumPosOf (Mml.drumChar d)

-- | 調号の位置 (ト音記号の五線上。ヘ音記号は 2 つ下)
sharpPos :: Array Int
sharpPos = [ 8, 5, 9, 6, 3, 7, 4 ]

-- | ♭ の調号を五線に書く位置 (si mi la re sol do fa の順)
flatPos :: Array Int
flatPos = [ 4, 7, 3, 6, 2, 5, 1 ]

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
  -- 再生位置の線以外を描いておく裏の canvas (再生中は線だけ描き直す)
  , base :: D.Element
  , baseCtx :: C.Ctx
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
  , cursorQueued :: Ref.Ref Boolean
  , drag :: Ref.Ref (Maybe Drag)
  , touches :: Ref.Ref (Map.Map Int { x :: Number, y :: Number })
  , touch :: Ref.Ref (Maybe Touch)
  , maps :: Ref.Ref (Array MapView)
  , mapDirty :: Ref.Ref Boolean
  }

-- | 1 小節の長さ (ティック)
barTicks :: Score -> Number
barTicks s = SM.barTicksOf s.meter

-- | 楽譜の調号 (♯ の数。未設定は 0)
curKeyOf :: Score -> Int
curKeyOf s = fromMaybe 0 s.key

-- | いま選んでいる入力の音長 (ティック)。付点なら 1.5 倍、3 連符なら 2/3 倍にする
curLen :: St -> Number
curLen st =
  let
    t1 = if st.dotted then st.baseLen * 1.5 else st.baseLen
    t2 = if st.triplet then (t1 * 2.0) / 3.0 else t1
  in
    max 1.0 (N.round t2)

-- | リズムでないパート (メロディのパート) の数
melodicCount :: Score -> Int
melodicCount s = A.length (A.filter (not <<< _.rhythm) s.parts)

-- | 曲の終わりの時刻 (楽譜の終端と、最後の音符の終わりのうち遅い方)
songEnd :: Score -> Number
songEnd s = max s.endTick (SM.notesEnd s.parts)

-- | いま選んでいるパート (範囲外なら仮のパート)
curPart :: St -> Part
curPart st = fromMaybe (SM.newPart "A" false 0) (A.index st.score.parts st.cur)

-- | 今のパートを書き換える
modifyPart :: (Part -> Part) -> St -> St
modifyPart f st = st { score = st.score { parts = fromMaybe st.score.parts (A.modifyAt st.cur f st.score.parts) } }

-- | 選択中の音符 (いまのパートの中で)
selected :: St -> Array SNote
selected st = A.filter (\n -> Set.member n.id st.sel) (curPart st).notes

-- | カーソルが楽譜の終端を越えたら、終端を小節の区切りまで延ばす
extendEnd :: St -> St
extendEnd st =
  let
    bar = barTicks st.score
  in
    if st.cursor > st.score.endTick then st { score = st.score { endTick = N.ceil (st.cursor / bar) * bar } } else st

-- | パートの音部記号を決める。リズムは打楽器記号、指定があればそれ。
-- | 自動のときは、音がなければ音色 (32〜39 はベース) で、あれば音高の中央値が A3 (57) 未満ならヘ音記号、それ以上ならト音記号
clefOf :: Part -> String
clefOf p
  | p.rhythm = "perc"
  | p.clef == "treble" || p.clef == "bass" = p.clef
  | A.null p.notes = if p.patch >= 32 && p.patch < 40 then "bass" else "treble"
  | otherwise =
      let arr = A.sort (map _.note p.notes)
      in if at 0 (A.length arr / 2) arr < 57 then "bass" else "treble"

-- | 第 1 線の音 (全音階番号): G2 / E4
clefRef :: String -> Int
clefRef c = if c == "bass" then 18 else 30

-- | 全音階番号 → 変化記号の付かない音 (白鍵) のノート番号
naturalOf :: Int -> Int
naturalOf d = (divF d 7 + 1) * 12 + at 0 (modP d 7) SM.naturalPC

-- | 全音階番号 d の音を、調号どおりの高さにする
keyedOf :: Int -> Int -> Int
keyedOf k d = naturalOf d + at 0 (modP d 7) (SM.keyAccs k)

-- | 音符の五線上の位置 (第 1 線を 0 として、線・間ごとに 1 ずつ)。ドラムは打楽器用の位置、それ以外は音の綴り (調号 k による) と音部記号から計算する
posOfNote :: Int -> Part -> SNote -> Int
posOfNote k p n = if p.rhythm then drumPos n.drum else (SM.spell n.note k).d - clefRef (clefOf p)

-- | 五線の左端から最初の音符までの余白 (px)。音部記号と調号 (数が多いほど広い) の分
gutterOf :: Int -> Number
gutterOf k = 86.0 + toN (abs k) * 7.0 + 30.0
  where
  abs x = if x < 0 then -x else x

-- | 描画・位置計算に使う今の見え方
type View = { sl :: Number, sTop :: Number, gutter :: Number, ppt :: Number, w :: Number, h :: Number, dpr :: Number }

-- | いまの見え方 (スクロール・拡大・幅・余白) をまとめて読む。描画や座標の計算はこれを使う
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

-- | ティック → 画面の x 座標
xOf :: View -> Number -> Number
xOf v tick = v.gutter + tick * v.ppt - v.sl

-- | パート (行) の上端の y 座標
rowTop :: View -> Int -> Number
rowTop v row = header + toN row * staffH - v.sTop

-- | 行の五線の一番下の線の y 座標
staffBottom :: View -> Int -> Number
staffBottom v row = rowTop v row + staffTop + 4.0 * ls

-- | 行の五線上の位置 → 画面の y 座標 (位置 1 つで線間の半分だけ動く)
yOfPos :: View -> Int -> Int -> Number
yOfPos v row pos = staffBottom v row - toN pos * (ls / 2.0)

-- 調号に合わせた音名 (例: B♭4)
noteLabel :: Int -> Int -> String
noteLabel k midi =
  let sp = SM.spell midi k
  in SCU.slice (modP sp.d 7) (modP sp.d 7 + 1) "CDEFGAB" <> (if sp.acc > 0 then "♯" else if sp.acc < 0 then "♭" else "") <> show (divF sp.d 7)

type Shape = { ticks :: Number, typ :: Int, dots :: Int, tri :: Boolean }

-- | 音符の形の一覧 (全音符〜64 分音符、付点、3 連符)。長さ (ティック)・音価・付点の数・3 連符かを持つ
shapes :: Array Shape
shapes = A.concatMap
  ( \typ ->
      let t = whole / toN typ
      in [ { ticks: t, typ, dots: 0, tri: false } ]
        <> (if typ <= 32 then [ { ticks: t * 1.5, typ, dots: 1, tri: false } ] else [])
        <> (if typ >= 2 && typ <= 32 then [ { ticks: (t * 2.0) / 3.0, typ, dots: 0, tri: true } ] else [])
  )
  [ 1, 2, 4, 8, 16, 32, 64 ]

-- | 3 連符を除いた形を長い順に並べたもの (長さを分割するとき、長い方から切り出す)
shapeGreedy :: Array Shape
shapeGreedy = A.reverse (A.sortWith _.ticks (A.filter (not <<< _.tri) shapes))

-- | 長さがちょうど 1 つの形で表せるなら、その形
shapeExact :: Number -> Maybe Shape
shapeExact t = A.find (\s -> s.ticks == t) shapes

-- | 一番短い形 (64 分音符、3 ティック)。分割した端数がこれより短いときの代わり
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

-- | 整数の 2 を底とする対数の切り捨て (符尾の数を求めるのに使う)
log2i :: Int -> Int
log2i n = if n <= 1 then 0 else 1 + log2i (n / 2)

-- | 画面の y 座標 → 行の五線上の位置 (クリック位置から音高を決める)
posAt :: View -> Int -> Number -> Int
posAt v row y = truncI (N.round ((staffBottom v row - y) / (ls / 2.0)))

-- | 条件を満たす最後の要素
findLast :: forall a. (a -> Boolean) -> Array a -> Maybe a
findLast f xs = A.find f (A.reverse xs)
