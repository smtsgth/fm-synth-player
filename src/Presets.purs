-- | プリセット音色バンク
-- |
-- |   @0〜@127   メロディ楽器 128 音色 (GM の並び順に準拠した 16 系統 × 8 音色)
-- |   @128〜@159 拡張音色 32 音色 (FM らしい音・チップチューンなど 4 系統 × 8 音色。gm は MIDI 書き出し時の楽器番号)
-- |   @160〜@177 ドラムキット 18 音色 (MML のリズムトラック R で B S H O C Y T M L P W K F G U N X Q として使う)
-- |
-- | 各オペレータ: AR(0-31) DR(0-31) SR(0-31) RR(0-15) SL(0-15) TL(0-127) KS(0-3) MUL(0-15) DT(-7〜7) AM WAVE
-- |   MUL 0 は 0.5 倍。TL は 1 段 0.75 dB の減衰。
-- |   WAVE: 0 サイン / 1 ハーフサイン / 2 絶対値サイン / 3 矩形 / 4 ノコギリ / 5 ノイズ
-- | ドラム音色は note (発音する音程) と pan (定位) を持つ。gm は拡張音色だけ (それ以外は -1)。
module Presets
  ( Op
  , Lfo
  , Pitch
  , Patch
  , presetBank
  , waveNames
  , drumKeys
  , extFirst
  , drumFirst
  , drumCount
  , bankSize
  , patchFamilies
  , familySize
  , offOp
  , opCount
  , algCount
  , Algorithm
  , algorithms
  , waveNoise
  , maxNote
  , maxPan
  , middleC
  , centerPan
  , defLfo
  , defPitch
  ) where

import Prelude

import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple, fst, snd)
import Data.Tuple.Nested ((/\))
import Util (truncI, toN)

type Op =
  { ar :: Int, dr :: Int, sr :: Int, rr :: Int, sl :: Int, tl :: Int, ks :: Int, mul :: Int, dt :: Int, am :: Boolean, wave :: Int }

type Lfo = { freq :: Number, pmd :: Number, amd :: Number }

type Pitch = { start :: Number, time :: Number }

type Patch =
  { name :: String
  , alg :: Int
  , fb :: Int
  , lfo :: Lfo
  , pitch :: Pitch
  , ops :: Array Op
  , gm :: Int
  , note :: Int
  , pan :: Int
  }

-- | オペレータの波形の名前 (番号 0〜5 の順。Synth.Engine の波形表と対応)
waveNames :: Array String
waveNames = [ "サイン", "ハーフサイン", "絶対値サイン", "矩形", "ノコギリ", "ノイズ" ]

-- | ドラムの PC キーの並び (ドラム番号の順。Mml.drums と同じ並び)
drumKeys :: String
drumKeys = "BSHOCYTMLPWKFGUNXQ"

-- | 拡張音色 (GM 128 音の外に足した音色) の最初の番号
extFirst :: Int
extFirst = 128

-- | ドラム音色の最初の番号 (160〜177 の 18 種)
drumFirst :: Int
drumFirst = 160

-- | ドラム音色の数
drumCount :: Int
drumCount = 18

-- | 音色バンクの大きさ (メロディ + 拡張 + ドラム)
bankSize :: Int
bankSize = drumFirst + drumCount

-- | 1 つの系統の音色の数 (音色番号 / familySize が系統の番号)
familySize :: Int
familySize = 8

-- | 1 音色のオペレータの数
opCount :: Int
opCount = 4

-- | アルゴリズム (オペレータのつなぎ方)。OP1〜OP4 は 0〜3 の番号。
-- | edges は (変調する側, 変調される側) で、音源は番号の順に計算するので、変調する側のほうが小さい番号になる。
-- | carriers は音を出力するオペレータ (キャリア)
type Algorithm = { edges :: Array (Tuple Int Int), carriers :: Array Int }

-- | アルゴリズムの一覧 (音色の alg の番号の順)。
-- | 音源の係数表 (Synth.Engine の routing) と、音色エディタの図 (App.PatchEditor) はここから作る
algorithms :: Array Algorithm
algorithms =
  [ { edges: [ 0 /\ 1, 1 /\ 2, 2 /\ 3 ], carriers: [ 3 ] } -- 0: 1→2→3→4
  , { edges: [ 0 /\ 2, 1 /\ 2, 2 /\ 3 ], carriers: [ 3 ] } -- 1: (1+2)→3→4
  , { edges: [ 1 /\ 2, 0 /\ 3, 2 /\ 3 ], carriers: [ 3 ] } -- 2: (1 + (2→3))→4
  , { edges: [ 0 /\ 1, 1 /\ 3, 2 /\ 3 ], carriers: [ 3 ] } -- 3: ((1→2) + 3)→4
  , { edges: [ 0 /\ 1, 2 /\ 3 ], carriers: [ 1, 3 ] } -- 4: (1→2) + (3→4)
  , { edges: [ 0 /\ 1, 0 /\ 2, 0 /\ 3 ], carriers: [ 1, 2, 3 ] } -- 5: 1→(2, 3, 4)
  , { edges: [ 0 /\ 1 ], carriers: [ 1, 2, 3 ] } -- 6: (1→2) + 3 + 4
  , { edges: [], carriers: [ 0, 1, 2, 3 ] } -- 7: 1 + 2 + 3 + 4
  ]

-- | アルゴリズムの数 (音源は番号を algCount - 1 でマスクするので、2 の累乗にする)
algCount :: Int
algCount = A.length algorithms

-- | ノイズ波形の番号 (waveNames の最後)
waveNoise :: Int
waveNoise = 5

-- | MIDI のノート番号の最大 (0〜127)
maxNote :: Int
maxNote = 127

-- | 定位の最大 (0 左端 〜 127 右端)
maxPan :: Int
maxPan = 127

-- | 中央の定位
centerPan :: Int
centerPan = 64

-- | 中央のド (o4 の c) のノート番号。ドラム以外の音色の note にも入れる
middleC :: Int
middleC = 60

-- | 音色の系統 (8 音ごとの GM の分類名。拡張の系統を含む)
patchFamilies :: Array String
patchFamilies =
  [ "ピアノ", "クロマチック・パーカッション", "オルガン", "ギター", "ベース", "ストリングス", "アンサンブル", "ブラス"
  , "リード", "パイプ", "シンセリード", "シンセパッド", "シンセ効果", "民族楽器", "パーカッシブ", "効果音"
  , "拡張: FM キー・ベル", "拡張: FM ベース・リード", "拡張: チップチューン", "拡張: パッド・効果"
  ]

-- | 波形番号: ノイズ (下の音色の表で使う短い名前)
noise :: Int
noise = waveNoise

-- | 波形番号: 矩形
square :: Int
square = 3

-- | オペレータ (ar dr sr rr sl tl ks mul dt wave am)
o :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Op
o ar dr sr rr sl tl ks mul dt wave am = { ar, dr, sr, rr, sl, tl, ks, mul, dt, am: am /= 0, wave }

-- | オペレータ (dt・波形・AM を既定にした短い書き方)
o8 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Op
o8 ar dr sr rr sl tl ks mul = o ar dr sr rr sl tl ks mul 0 0 0

-- | 鳴らさないオペレータ (TL を最大にして無音)。アルゴリズムの穴埋めに使う
offOp :: Op
offOp = o8 31 0 0 15 0 127 0 1

-- | 音色を作る (名前・アルゴリズム・フィードバック・オペレータ 4 つ・LFO・ピッチ)。GM 番号は -1、音程 60、定位中央
mk :: String -> Int -> Int -> Array Op -> Lfo -> Pitch -> Patch
mk name alg fb ops lfo pitch = { name, alg, fb, lfo, pitch, ops, gm: -1, note: middleC, pan: centerPan }

-- | LFO を作る (周波数 Hz・ビブラートの深さ cent・トレモロの深さ dB)
lfoOf :: Number -> Number -> Number -> Lfo
lfoOf freq pmd amd = { freq, pmd, amd }

-- | 既定の LFO (5 Hz、効果なし)
defLfo :: Lfo
defLfo = lfoOf 5.0 0.0 0.0

-- | 既定のピッチエンベロープ (なし)
defPitch :: Pitch
defPitch = { start: 0.0, time: 0.05 }

-- | レートを b だけ上げる (上限 31)
up :: Int -> Int -> Int
up a b = min 31 (a + b)

-- ---- 音色ジェネレータの引数 (名前 /\ 値 の並び。JS 版の { bright: 28, ... } にあたる)
type P = Array (Tuple String Number)

-- | ジェネレータの引数から名前の値を探す
look :: P -> String -> Maybe Number
look p k = snd <$> A.find (\t -> fst t == k) p

-- | p の k、なければ d
g :: P -> String -> Int -> Int
g p k d = fromMaybe d (truncI <$> look p k)

has :: P -> String -> Boolean
has p k = case look p k of
  Just x -> x /= 0.0
  Nothing -> false

-- | p に lfo があればそれ、なければ (freq, 既定の pmd キーと既定値, 既定の amd キーと既定値)
lfoP :: P -> Lfo -> Lfo
lfoP p d = case look p "lfo0", look p "lfo1", look p "lfo2" of
  Just a, Just b, Just c -> lfoOf a b c
  _, _, _ -> d

-- | p にピッチエンベロープの指定 (pitch0・pitch1) があればそれ、なければ d
pitchP :: P -> Pitch -> Pitch
pitchP p d = case look p "pitch0", look p "pitch1" of
  Just a, Just b -> { start: a, time: b }
  _, _ -> d

-- | 鍵盤系 (ピアノ・エレピなど) のジェネレータ。bright (明るさ) などの引数から音色を作る。
-- | 以下のジェネレータも同じ形 (名前と引数 → 音色): mallet マレット・鉄琴 / organ オルガン / pluck 撥弦 /
-- | bass ベース / bowed 弓弦 / brass 金管 / reed リード / pipe 笛 / lead リード音 / voice 声 / perc 打楽器 / nfx 効果音
keys :: String -> P -> Patch
keys n p =
  let
    b = g p "bright" 30
    mdr = g p "mdr" 8
    dr = g p "dr" 5
    ks = g p "ks" 2
    sl = g p "sl" 3
    sr = g p "sr" 2
    rr = g p "rr" 7
  in
    mk n 4 (g p "fb" 3)
      [ o 31 mdr 2 rr 4 b ks (g p "mul" 1) 0 (g p "mwave" 0) 0
      , o8 31 dr sr rr sl 0 ks 1
      , o8 31 (up mdr 1) 2 rr 4 (g p "bright2" (b + 6)) ks (g p "mul2" 1)
      , o 31 dr sr rr sl 2 ks (g p "cmul2" 1) (g p "dt" 1) 0 0
      ]
      (lfoP p defLfo)
      defPitch

mallet :: String -> P -> Patch
mallet n p =
  let
    b = g p "bright" 28
    dr = g p "dr" 7
    mdr = g p "mdr" (up dr 3)
    mul = g p "mul" 4
    cmul = g p "cmul" 1
    rr = g p "rr" 6
    am = if has p "am" then 1 else 0
  in
    mk n 4 (g p "fb" 0)
      [ o 31 mdr mdr 6 15 b 2 mul (g p "dt" 0) 0 0
      , o 31 dr dr rr 15 0 2 cmul 0 0 am
      , o8 31 (up mdr 2) (up mdr 2) 6 15 (b + 10) 2 (g p "mul2" (min 15 (mul * 2 + 1)))
      , o 31 dr dr rr 15 (g p "tl2" 10) 2 (g p "cmul2" cmul) 2 0 am
      ]
      (lfoP p defLfo)
      defPitch

organ :: String -> P -> Patch
organ n p =
  let
    m = [ g p "muls0" 0, g p "muls1" 1, g p "muls2" 2, g p "muls3" 4 ]
    t = [ g p "tls0" 14, g p "tls1" 6, g p "tls2" 10, g p "tls3" 16 ]
    rr = g p "rr" 9
    am = if has p "am" then 1 else 0
    ops0 = A.mapWithIndex (\i mul -> o (g p "ar" 31) 0 0 rr 0 (fromMaybe 0 (A.index t i)) 0 mul (if i == 3 then g p "dt" 0 else 0) (g p "wave" 0) am) m
    ops = if has p "perc" then fromMaybe ops0 (A.updateAt 3 (o8 31 10 10 rr 15 (g p "perc" 0) 0 (g p "percMul" 3)) ops0) else ops0
  in
    mk n 7 (g p "fb" 0) ops (lfoP p (lfoOf 6.5 (toN (g p "vib" 4)) (toN (g p "amd" 0)))) defPitch

pluck :: String -> P -> Patch
pluck n p =
  let
    b = g p "bright" 26
    mdr = g p "mdr" 12
    dr = g p "dr" 7
    sr = g p "sr" 4
    rr = g p "rr" 8
    sl = g p "sl" 8
  in
    mk n 4 (g p "fb" 4)
      [ o8 31 mdr 4 rr 6 b 2 (g p "mul" 1)
      , o8 31 dr sr rr sl 0 2 1
      , o8 31 (up mdr 2) 6 rr 8 (g p "bright2" (b + 8)) 2 (g p "mul2" 3)
      , o 31 (up dr 1) sr rr sl 6 2 (g p "cmul2" 1) (g p "dt" 2) 0 0
      ]
      (lfoP p defLfo)
      defPitch

bass :: String -> P -> Patch
bass n p =
  let
    b = g p "bright" 26
    mdr = g p "mdr" 11
    dr = g p "dr" 5
    sr = g p "sr" 2
    rr = g p "rr" 10
  in
    mk n 4 (g p "fb" 5)
      [ o 31 mdr 4 rr (g p "msl" 5) b 1 (g p "mul" 1) 0 (g p "mwave" 0) 0
      , o 31 dr sr rr 1 0 1 (g p "cmul" 1) 0 (g p "wave" 0) 0
      , o8 31 (g p "mdr2" 14) 6 rr 8 (g p "bright2" 38) 1 (g p "mul2" 3)
      , o 31 dr sr rr 1 6 1 (g p "cmul" 1) 1 (g p "wave" 0) 0
      ]
      (lfoP p defLfo)
      defPitch

bowed :: String -> P -> Patch
bowed n p =
  let
    ar = g p "ar" 11
    b = g p "bright" 30
    rr = g p "rr" 6
    dt = g p "dt" 1
    am = if has p "am" then 1 else 0
  in
    mk n 4 (g p "fb" 2)
      [ o (up ar 1) 2 0 rr 1 b 0 (g p "mul" 1) 0 (g p "mwave" 0) 0
      , o ar (g p "dr" 2) (g p "sr" 0) rr (g p "sl" 1) 4 0 (g p "cmul" 1) dt (g p "wave" 0) am
      , o8 (up ar 1) 2 0 rr 1 (g p "bright2" (b + 2)) 0 (g p "mul2" 1)
      , o ar (g p "dr" 2) (g p "sr" 0) rr (g p "sl" 1) 4 0 (g p "cmul2" (g p "cmul" 1)) (-dt - 1) (g p "wave" 0) am
      ]
      (lfoP p (lfoOf 5.5 (toN (g p "vib" 7)) (toN (g p "amd" 0))))
      defPitch

-- | パッド: bowed の ar 8・rr 4 を既定に
pad :: String -> P -> Patch
pad n p = bowed n (p <> [ "ar" /\ 8.0, "rr" /\ 4.0 ])

brass :: String -> P -> Patch
brass n p =
  let
    ar = g p "ar" 16
    b = g p "bright" 24
    dr = g p "dr" 4
    sl = g p "sl" 1
    sr = g p "sr" 0
    rr = g p "rr" 8
    dt = g p "dt" 2
  in
    mk n 4 (g p "fb" 5)
      [ o8 (max 1 (ar - 2)) 6 sr rr 2 b 1 (g p "mul" 1)
      , o8 ar dr sr rr sl 0 1 1
      , o (max 1 (ar - 3)) 6 sr rr 2 (b + 2) 1 (g p "mul" 1) dt 0 0
      , o ar dr sr rr sl 2 1 1 (-dt) 0 0
      ]
      (lfoP p (lfoOf 5.5 (toN (g p "vib" 6)) 0.0))
      defPitch

reed :: String -> P -> Patch
reed n p =
  let
    ar = g p "ar" 17
    b = g p "bright" 28
    rr = g p "rr" 8
  in
    mk n 4 (g p "fb" 3)
      [ o8 ar 3 0 rr 1 b 1 (g p "mul" 2)
      , o8 ar 2 0 rr 1 0 1 1
      , o8 ar 3 0 rr 1 (g p "bright2" (b + 6)) 1 (g p "mul2" 1)
      , o ar 2 0 rr 1 (g p "tl2" 10) 1 (g p "cmul2" 2) (g p "dt" 0) 0 0
      ]
      (lfoP p (lfoOf 5.0 (toN (g p "vib" 5)) 0.0))
      defPitch

pipe :: String -> P -> Patch
pipe n p =
  let
    ar = g p "ar" 13
    mul = g p "mul" 1
    rr = g p "rr" 7
  in
    mk n 6 (g p "fb" 4)
      [ o8 ar 2 0 rr 1 (g p "bright" 40) 0 mul
      , o (max 1 (ar - 1)) 1 0 rr 1 2 0 mul 0 0 1
      , o8 ar 1 0 rr 1 (g p "h2" 26) 0 (min 15 (mul * 2))
      , o ar (g p "bdr" 4) 0 rr 2 (g p "breath" 52) 0 8 0 noise 0
      ]
      (lfoP p (lfoOf 5.0 (toN (g p "vib" 6)) 1.0))
      defPitch

lead :: String -> P -> Patch
lead n p =
  let
    b = g p "bright" 20
    ar = g p "ar" 31
    rr = g p "rr" 8
    am = if has p "am" then 1 else 0
  in
    mk n 4 (g p "fb" 6)
      [ o 31 2 0 8 1 b 1 (g p "mul" 1) 0 (g p "mwave" 0) 0
      , o ar (g p "dr" 2) 0 rr 1 0 1 (g p "cmul" 1) 0 (g p "wave" 0) am
      , o8 31 3 0 8 1 (g p "bright2" 36) 1 (g p "mul2" 2)
      , o ar (g p "dr" 2) 0 rr 1 (g p "tl2" 4) 1 (g p "cmul2" 1) (g p "dt" 3) (g p "wave2" (g p "wave" 0)) am
      ]
      (lfoP p (lfoOf 5.8 (toN (g p "vib" 10)) (toN (g p "amd" 0))))
      (pitchP p defPitch)

voice :: String -> P -> Patch
voice n p =
  let
    ar = g p "ar" 10
    rr = g p "rr" 6
  in
    mk n 5 (g p "fb" 1)
      [ o8 ar 2 0 6 1 (g p "bright" 38) 0 1
      , o ar 2 0 rr 1 4 0 1 1 0 1
      , o ar 2 0 rr 1 (g p "f2" 14) 0 (g p "mul2" 3) (-1) 0 0
      , o ar 2 0 rr 1 (g p "f3" 20) 0 (g p "mul3" 4) 2 0 0
      ]
      (lfoP p (lfoOf 5.2 (toN (g p "vib" 8)) 1.0))
      defPitch

perc :: String -> P -> Patch
perc n p =
  let
    dr = g p "dr" 10
    ndr = g p "ndr" 14
    rr = g p "rr" 9
  in
    mk n 6 (g p "fb" 0)
      [ o8 31 dr dr rr 15 (g p "mod" 30) 0 (g p "mul" 1)
      , o 31 dr dr rr 15 (g p "tl" 0) 0 (g p "cmul" 1) 0 (g p "wave" 0) 0
      , o 31 ndr ndr 10 15 (g p "noise" 127) 0 15 0 noise 0
      , offOp
      ]
      defLfo
      { start: fromMaybe 0.0 (look p "ps"), time: fromMaybe 0.05 (look p "pt") }

nfx :: String -> P -> Patch
nfx n p =
  let
    ar = g p "ar" 31
    dr = g p "dr" 0
    sr = g p "sr" 0
    rr = g p "rr" 8
    sl = g p "sl" 0
  in
    mk n 4 0
      [ offOp
      , offOp
      , o ar dr sr rr sl (g p "mod" 8) 0 15 0 noise 0
      , o ar dr sr rr sl 0 0 (g p "mul" 4) 0 (g p "wave" 0) (if has p "am" then 1 else 0)
      ]
      (lfoP p defLfo)
      (pitchP p defPitch)

-- | 1 オペレータだけ鳴らすファミコン風の単純な波形
chip :: String -> P -> Patch
chip n p =
  let
    ar = g p "ar" 31
    dr = g p "dr" 0
    sl = g p "sl" 0
    sr = g p "sr" 0
    rr = g p "rr" 10
    hasMod = look p "mod" /= Nothing
    ops0 = [ offOp, offOp, offOp, o ar dr sr rr sl (g p "tl" 2) 0 (g p "mul" 1) 0 (g p "wave" square) 0 ]
    ops = if hasMod then fromMaybe ops0 (A.updateAt 2 (o 31 (g p "mdr" 0) 0 rr (g p "msl" 0) (g p "mod" 0) 0 (g p "mmul" 1) 0 (g p "mwave" 0) 0) ops0) else ops0
  in
    mk n (if hasMod then 4 else 7) 0 ops (lfoP p (lfoOf 6.0 (toN (g p "vib" 0)) 0.0)) (pitchP p defPitch)

-- | 音色に GM のプログラム番号を付ける (MIDI の読み書きで使う)
gm :: Int -> Patch -> Patch
gm prog patch = patch { gm = prog }

-- | メロディ用の 128 音色 (GM の並び)
melodic :: Array Patch
melodic =
  [ keys "Grand Piano" [ "bright" /\ 28.0 , "mdr" /\ 9.0 , "fb" /\ 2.0 ]
  , keys "Bright Piano" [ "bright" /\ 22.0 , "mdr" /\ 8.0 , "fb" /\ 3.0 ]
  , keys "Electric Grand" [ "bright" /\ 24.0 , "fb" /\ 4.0 , "dt" /\ 2.0 , "mul2" /\ 2.0 ]
  , keys "Honky-tonk" [ "bright" /\ 26.0 , "dt" /\ 7.0 ]
  , keys "E.Piano 1" [ "bright" /\ 40.0 , "mul" /\ 14.0 , "mdr" /\ 10.0 , "bright2" /\ 32.0 , "ks" /\ 2.0 ]
  , keys "E.Piano 2" [ "bright" /\ 30.0 , "mul" /\ 1.0 , "mul2" /\ 8.0 , "bright2" /\ 38.0 , "fb" /\ 2.0 , "dr" /\ 4.0 ]
  , pluck "Harpsichord" [ "bright" /\ 18.0 , "mul" /\ 3.0 , "dr" /\ 7.0 , "fb" /\ 5.0 , "mul2" /\ 5.0 ]
  , pluck "Clavinet" [ "bright" /\ 16.0 , "mul" /\ 1.0 , "mdr" /\ 9.0 , "dr" /\ 9.0 , "fb" /\ 6.0 , "mul2" /\ 2.0 ]
  , mallet "Celesta" [ "mul" /\ 4.0 , "cmul" /\ 2.0 , "bright" /\ 32.0 , "dr" /\ 6.0 ]
  , mallet "Glockenspiel" [ "mul" /\ 7.0 , "cmul" /\ 4.0 , "bright" /\ 30.0 , "dr" /\ 6.0 ]
  , mallet "Music Box" [ "mul" /\ 5.0 , "cmul" /\ 2.0 , "bright" /\ 30.0 , "dr" /\ 7.0 ]
  , mallet "Vibraphone" [ "mul" /\ 4.0 , "bright" /\ 34.0 , "dr" /\ 4.0 , "am" /\ 1.0 , "lfo0" /\ 5.5 , "lfo1" /\ 0.0 , "lfo2" /\ 4.0 ]
  , mallet "Marimba" [ "mul" /\ 4.0 , "bright" /\ 30.0 , "dr" /\ 9.0 , "mdr" /\ 14.0 ]
  , mallet "Xylophone" [ "mul" /\ 3.0 , "bright" /\ 26.0 , "dr" /\ 11.0 , "cmul" /\ 2.0 ]
  , mallet "Tubular Bells" [ "mul" /\ 7.0 , "cmul" /\ 2.0 , "bright" /\ 24.0 , "dr" /\ 4.0 ]
  , pluck "Dulcimer" [ "bright" /\ 22.0 , "mul" /\ 3.0 , "dr" /\ 6.0 , "dt" /\ 3.0 ]
  , organ "Drawbar Organ" [ "muls0" /\ 0.0 , "muls1" /\ 1.0 , "muls2" /\ 2.0 , "muls3" /\ 4.0 , "tls0" /\ 14.0 , "tls1" /\ 6.0 , "tls2" /\ 10.0 , "tls3" /\ 16.0 ]
  , organ "Percussive Organ" [ "muls0" /\ 0.0 , "muls1" /\ 1.0 , "muls2" /\ 2.0 , "muls3" /\ 3.0 , "tls0" /\ 16.0 , "tls1" /\ 6.0 , "tls2" /\ 12.0 , "tls3" /\ 0.0 , "perc" /\ 6.0 , "percMul" /\ 3.0 ]
  , organ "Rock Organ" [ "muls0" /\ 0.0 , "muls1" /\ 1.0 , "muls2" /\ 2.0 , "muls3" /\ 3.0 , "tls0" /\ 10.0 , "tls1" /\ 4.0 , "tls2" /\ 6.0 , "tls3" /\ 12.0 , "fb" /\ 3.0 , "vib" /\ 8.0 ]
  , organ "Church Organ" [ "muls0" /\ 0.0 , "muls1" /\ 1.0 , "muls2" /\ 2.0 , "muls3" /\ 4.0 , "tls0" /\ 6.0 , "tls1" /\ 4.0 , "tls2" /\ 8.0 , "tls3" /\ 10.0 , "rr" /\ 6.0 , "fb" /\ 1.0 , "ar" /\ 22.0 ]
  , reed "Reed Organ" [ "ar" /\ 20.0 , "bright" /\ 34.0 , "vib" /\ 2.0 ]
  , reed "Accordion" [ "ar" /\ 20.0 , "bright" /\ 26.0 , "vib" /\ 6.0 , "fb" /\ 4.0 , "dt" /\ 4.0 ]
  , reed "Harmonica" [ "ar" /\ 18.0 , "bright" /\ 24.0 , "vib" /\ 10.0 , "mul" /\ 1.0 ]
  , reed "Tango Accordion" [ "ar" /\ 21.0 , "bright" /\ 28.0 , "fb" /\ 4.0 , "dt" /\ (-4.0) ]
  , pluck "Nylon Guitar" [ "bright" /\ 32.0 , "dr" /\ 6.0 , "fb" /\ 2.0 ]
  , pluck "Steel Guitar" [ "bright" /\ 24.0 , "dr" /\ 6.0 , "mul2" /\ 4.0 , "fb" /\ 3.0 ]
  , pluck "Jazz Guitar" [ "bright" /\ 36.0 , "dr" /\ 6.0 , "fb" /\ 1.0 ]
  , pluck "Clean Guitar" [ "bright" /\ 26.0 , "dr" /\ 5.0 , "sr" /\ 2.0 , "sl" /\ 5.0 , "fb" /\ 4.0 ]
  , pluck "Muted Guitar" [ "bright" /\ 28.0 , "dr" /\ 12.0 , "sr" /\ 10.0 , "rr" /\ 12.0 , "sl" /\ 15.0 ]
  , lead "Overdrive Guitar" [ "bright" /\ 12.0 , "fb" /\ 7.0 , "bright2" /\ 24.0 , "vib" /\ 4.0 ]
  , lead "Distortion Guitar" [ "bright" /\ 8.0 , "fb" /\ 7.0 , "bright2" /\ 18.0 , "wave" /\ 3.0 , "vib" /\ 4.0 ]
  , mallet "Guitar Harmonics" [ "mul" /\ 2.0 , "cmul" /\ 2.0 , "bright" /\ 40.0 , "dr" /\ 5.0 ]
  , bass "Acoustic Bass" [ "bright" /\ 34.0 , "dr" /\ 6.0 , "fb" /\ 2.0 ]
  , bass "Finger Bass" [ "bright" /\ 28.0 , "dr" /\ 5.0 ]
  , bass "Pick Bass" [ "bright" /\ 22.0 , "mdr" /\ 13.0 ]
  , bass "Fretless Bass" [ "bright" /\ 32.0 , "mdr" /\ 4.0 , "dr" /\ 3.0 , "fb" /\ 2.0 , "msl" /\ 2.0 ]
  , bass "Slap Bass 1" [ "bright" /\ 18.0 , "mdr" /\ 15.0 , "fb" /\ 6.0 , "mul2" /\ 5.0 , "bright2" /\ 28.0 ]
  , bass "Slap Bass 2" [ "bright" /\ 16.0 , "mdr" /\ 16.0 , "fb" /\ 7.0 , "mul2" /\ 7.0 , "bright2" /\ 30.0 ]
  , bass "Synth Bass 1" [ "bright" /\ 26.0 , "fb" /\ 6.0 , "mul2" /\ 3.0 ]
  , bass "Synth Bass 2" [ "bright" /\ 20.0 , "fb" /\ 7.0 , "mdr" /\ 9.0 , "wave" /\ 4.0 , "bright2" /\ 44.0 ]
  , bowed "Violin" [ "ar" /\ 14.0 , "bright" /\ 26.0 , "vib" /\ 12.0 , "fb" /\ 3.0 ]
  , bowed "Viola" [ "ar" /\ 13.0 , "bright" /\ 28.0 , "vib" /\ 10.0 ]
  , bowed "Cello" [ "ar" /\ 13.0 , "bright" /\ 30.0 , "vib" /\ 10.0 ]
  , bowed "Contrabass" [ "ar" /\ 12.0 , "bright" /\ 30.0 , "vib" /\ 6.0 ]
  , bowed "Tremolo Strings" [ "ar" /\ 12.0 , "bright" /\ 28.0 , "am" /\ 1.0 , "lfo0" /\ 8.0 , "lfo1" /\ 0.0 , "lfo2" /\ 8.0 ]
  , pluck "Pizzicato" [ "bright" /\ 34.0 , "dr" /\ 10.0 , "sl" /\ 15.0 , "sr" /\ 8.0 , "rr" /\ 9.0 , "fb" /\ 1.0 ]
  , pluck "Harp" [ "bright" /\ 36.0 , "dr" /\ 5.0 , "mul2" /\ 2.0 , "fb" /\ 1.0 ]
  , perc "Timpani" [ "ps" /\ 2.0 , "pt" /\ 0.2 , "dr" /\ 7.0 , "mod" /\ 36.0 , "noise" /\ 60.0 , "ndr" /\ 16.0 ]
  , bowed "Strings" [ "ar" /\ 11.0 , "bright" /\ 30.0 ]
  , bowed "Slow Strings" [ "ar" /\ 8.0 , "bright" /\ 32.0 ]
  , bowed "Synth Strings 1" [ "ar" /\ 12.0 , "bright" /\ 24.0 , "fb" /\ 5.0 , "dt" /\ 2.0 ]
  , bowed "Synth Strings 2" [ "ar" /\ 10.0 , "bright" /\ 20.0 , "fb" /\ 6.0 , "dt" /\ 3.0 , "wave" /\ 4.0 , "bright2" /\ 60.0 ]
  , voice "Choir Aahs" [ "ar" /\ 10.0 , "mul2" /\ 3.0 ]
  , voice "Voice Oohs" [ "ar" /\ 10.0 , "bright" /\ 44.0 , "mul2" /\ 2.0 , "f2" /\ 18.0 , "f3" /\ 30.0 ]
  , voice "Synth Voice" [ "ar" /\ 12.0 , "bright" /\ 34.0 , "mul2" /\ 4.0 , "mul3" /\ 6.0 ]
  , brass "Orchestra Hit" [ "ar" /\ 31.0 , "bright" /\ 14.0 , "dr" /\ 10.0 , "sl" /\ 15.0 , "sr" /\ 8.0 , "rr" /\ 8.0 , "dt" /\ 4.0 ]
  , brass "Trumpet" [ "ar" /\ 17.0 , "bright" /\ 22.0 , "vib" /\ 8.0 ]
  , brass "Trombone" [ "ar" /\ 15.0 , "bright" /\ 26.0 ]
  , brass "Tuba" [ "ar" /\ 14.0 , "bright" /\ 30.0 , "fb" /\ 3.0 ]
  , brass "Muted Trumpet" [ "ar" /\ 17.0 , "bright" /\ 30.0 , "mul" /\ 3.0 , "fb" /\ 4.0 ]
  , brass "French Horn" [ "ar" /\ 13.0 , "bright" /\ 34.0 , "fb" /\ 2.0 ]
  , brass "Brass Section" [ "ar" /\ 16.0 , "bright" /\ 22.0 , "dt" /\ 5.0 ]
  , brass "Synth Brass 1" [ "ar" /\ 20.0 , "bright" /\ 18.0 , "fb" /\ 6.0 ]
  , brass "Synth Brass 2" [ "ar" /\ 14.0 , "bright" /\ 22.0 , "fb" /\ 5.0 , "vib" /\ 4.0 , "dt" /\ 4.0 ]
  , reed "Soprano Sax" [ "bright" /\ 22.0 , "mul" /\ 1.0 , "vib" /\ 8.0 , "fb" /\ 5.0 ]
  , reed "Alto Sax" [ "bright" /\ 20.0 , "mul" /\ 1.0 , "fb" /\ 5.0 , "vib" /\ 7.0 ]
  , reed "Tenor Sax" [ "bright" /\ 20.0 , "mul" /\ 1.0 , "fb" /\ 6.0 ]
  , reed "Baritone Sax" [ "bright" /\ 22.0 , "mul" /\ 1.0 , "fb" /\ 6.0 , "vib" /\ 3.0 ]
  , reed "Oboe" [ "bright" /\ 22.0 , "mul" /\ 3.0 , "fb" /\ 2.0 ]
  , reed "English Horn" [ "bright" /\ 26.0 , "mul" /\ 3.0 , "vib" /\ 4.0 ]
  , reed "Bassoon" [ "bright" /\ 24.0 , "mul" /\ 2.0 , "fb" /\ 3.0 , "vib" /\ 3.0 ]
  , reed "Clarinet" [ "bright" /\ 28.0 , "mul" /\ 2.0 , "fb" /\ 0.0 ]
  , pipe "Piccolo" [ "breath" /\ 50.0 , "h2" /\ 34.0 , "vib" /\ 7.0 ]
  , pipe "Flute" []
  , pipe "Recorder" [ "breath" /\ 60.0 , "h2" /\ 24.0 , "vib" /\ 0.0 ]
  , pipe "Pan Flute" [ "breath" /\ 40.0 , "ar" /\ 12.0 ]
  , pipe "Blown Bottle" [ "breath" /\ 36.0 , "h2" /\ 50.0 , "bright" /\ 50.0 ]
  , pipe "Shakuhachi" [ "breath" /\ 34.0 , "bright" /\ 36.0 , "vib" /\ 10.0 ]
  , pipe "Whistle" [ "breath" /\ 60.0 , "h2" /\ 60.0 , "bright" /\ 60.0 , "vib" /\ 6.0 ]
  , pipe "Ocarina" [ "breath" /\ 60.0 , "h2" /\ 40.0 , "bright" /\ 56.0 ]
  , lead "Square Lead" [ "wave" /\ 3.0 , "bright" /\ 127.0 , "bright2" /\ 127.0 , "fb" /\ 0.0 , "dt" /\ 2.0 , "vib" /\ 8.0 ]
  , lead "Saw Lead" [ "wave" /\ 4.0 , "bright" /\ 127.0 , "bright2" /\ 127.0 , "fb" /\ 0.0 , "dt" /\ 3.0 , "vib" /\ 8.0 ]
  , pipe "Calliope" [ "breath" /\ 44.0 , "h2" /\ 20.0 , "bright" /\ 30.0 ]
  , pipe "Chiff Lead" [ "breath" /\ 30.0 , "ar" /\ 20.0 , "bdr" /\ 12.0 , "h2" /\ 22.0 ]
  , lead "Charang" [ "fb" /\ 7.0 , "bright" /\ 10.0 , "bright2" /\ 30.0 ]
  , voice "Voice Lead" [ "ar" /\ 16.0 , "bright" /\ 30.0 , "vib" /\ 10.0 ]
  , lead "Fifths Lead" [ "wave" /\ 4.0 , "bright" /\ 127.0 , "bright2" /\ 127.0 , "fb" /\ 0.0 , "cmul" /\ 2.0 , "cmul2" /\ 3.0 , "dt" /\ 0.0 ]
  , lead "Bass + Lead" [ "wave" /\ 4.0 , "bright" /\ 127.0 , "bright2" /\ 127.0 , "fb" /\ 0.0 , "cmul2" /\ 0.0 , "dt" /\ 0.0 ]
  , pad "New Age Pad" [ "bright" /\ 30.0 , "mul2" /\ 3.0 , "bright2" /\ 40.0 ]
  , pad "Warm Pad" [ "bright" /\ 36.0 ]
  , pad "Polysynth" [ "ar" /\ 16.0 , "bright" /\ 22.0 , "wave" /\ 4.0 , "bright2" /\ 60.0 , "rr" /\ 6.0 ]
  , voice "Choir Pad" [ "ar" /\ 8.0 , "rr" /\ 4.0 ]
  , pad "Bowed Pad" [ "ar" /\ 9.0 , "bright" /\ 28.0 , "vib" /\ 4.0 ]
  , pad "Metallic Pad" [ "mul" /\ 7.0 , "bright" /\ 30.0 , "mul2" /\ 5.0 ]
  , pad "Halo Pad" [ "ar" /\ 7.0 , "mul2" /\ 2.0 , "bright2" /\ 34.0 , "vib" /\ 5.0 ]
  , pad "Sweep Pad" [ "ar" /\ 6.0 , "bright" /\ 20.0 , "wave" /\ 4.0 , "lfo0" /\ 0.3 , "lfo1" /\ 12.0 , "lfo2" /\ 0.0 ]
  , mallet "Rain" [ "mul" /\ 9.0 , "bright" /\ 28.0 , "dr" /\ 9.0 , "dt" /\ 3.0 ]
  , pad "Soundtrack" [ "ar" /\ 6.0 , "mul" /\ 5.0 , "bright" /\ 34.0 ]
  , mallet "Crystal" [ "mul" /\ 9.0 , "cmul" /\ 4.0 , "bright" /\ 28.0 , "dr" /\ 4.0 ]
  , pluck "Atmosphere" [ "bright" /\ 30.0 , "dr" /\ 3.0 , "sl" /\ 6.0 , "sr" /\ 1.0 , "rr" /\ 5.0 ]
  , pad "Brightness" [ "ar" /\ 12.0 , "bright" /\ 16.0 , "mul" /\ 4.0 ]
  , pad "Goblins" [ "ar" /\ 5.0 , "mul" /\ 7.0 , "fb" /\ 7.0 , "lfo0" /\ 0.8 , "lfo1" /\ 30.0 , "lfo2" /\ 0.0 ]
  , pad "Echoes" [ "ar" /\ 14.0 , "bright" /\ 26.0 , "am" /\ 1.0 , "lfo0" /\ 3.0 , "lfo1" /\ 0.0 , "lfo2" /\ 10.0 ]
  , lead "Sci-Fi" [ "mul2" /\ 9.0 , "bright2" /\ 24.0 , "lfo0" /\ 3.0 , "lfo1" /\ 40.0 , "lfo2" /\ 0.0 ]
  , pluck "Sitar" [ "bright" /\ 14.0 , "mul" /\ 2.0 , "fb" /\ 6.0 , "dr" /\ 4.0 , "sr" /\ 2.0 ]
  , pluck "Banjo" [ "bright" /\ 20.0 , "dr" /\ 9.0 , "mul2" /\ 5.0 ]
  , pluck "Shamisen" [ "bright" /\ 16.0 , "dr" /\ 10.0 , "mul" /\ 3.0 , "fb" /\ 5.0 ]
  , pluck "Koto" [ "bright" /\ 24.0 , "dr" /\ 6.0 , "mul" /\ 2.0 ]
  , mallet "Kalimba" [ "mul" /\ 3.0 , "bright" /\ 32.0 , "dr" /\ 8.0 ]
  , reed "Bagpipe" [ "ar" /\ 20.0 , "bright" /\ 16.0 , "mul" /\ 3.0 , "fb" /\ 6.0 , "vib" /\ 0.0 ]
  , bowed "Fiddle" [ "ar" /\ 15.0 , "bright" /\ 22.0 , "vib" /\ 14.0 , "fb" /\ 4.0 ]
  , reed "Shanai" [ "bright" /\ 16.0 , "mul" /\ 3.0 , "vib" /\ 12.0 , "fb" /\ 5.0 ]
  , mallet "Tinkle Bell" [ "mul" /\ 9.0 , "cmul" /\ 3.0 , "bright" /\ 24.0 , "dr" /\ 6.0 ]
  , mallet "Agogo" [ "mul" /\ 3.0 , "cmul" /\ 2.0 , "bright" /\ 26.0 , "dr" /\ 10.0 ]
  , mallet "Steel Drums" [ "mul" /\ 3.0 , "bright" /\ 24.0 , "dr" /\ 7.0 , "mul2" /\ 5.0 ]
  , perc "Woodblock" [ "dr" /\ 16.0 , "mod" /\ 24.0 , "mul" /\ 3.0 , "cmul" /\ 2.0 ]
  , perc "Taiko Drum" [ "ps" /\ 5.0 , "pt" /\ 0.06 , "dr" /\ 10.0 , "noise" /\ 30.0 , "ndr" /\ 12.0 ]
  , perc "Melodic Tom" [ "ps" /\ 7.0 , "pt" /\ 0.1 , "dr" /\ 10.0 , "noise" /\ 50.0 ]
  , perc "Synth Drum" [ "ps" /\ 12.0 , "pt" /\ 0.15 , "dr" /\ 9.0 , "mod" /\ 127.0 ]
  , nfx "Reverse Cymbal" [ "ar" /\ 6.0 , "rr" /\ 12.0 , "mul" /\ 12.0 ]
  , nfx "Fret Noise" [ "dr" /\ 16.0 , "sl" /\ 15.0 , "sr" /\ 16.0 , "mul" /\ 3.0 , "mod" /\ 16.0 ]
  , nfx "Breath Noise" [ "ar" /\ 14.0 , "dr" /\ 6.0 , "sl" /\ 6.0 , "mul" /\ 4.0 , "mod" /\ 6.0 ]
  , nfx "Seashore" [ "ar" /\ 4.0 , "dr" /\ 1.0 , "sl" /\ 2.0 , "mul" /\ 2.0 , "am" /\ 1.0 , "lfo0" /\ 0.2 , "lfo1" /\ 0.0 , "lfo2" /\ 14.0 ]
  , pipe "Bird Tweet" [ "breath" /\ 80.0 , "h2" /\ 60.0 , "bright" /\ 70.0 , "lfo0" /\ 14.0 , "lfo1" /\ 100.0 , "lfo2" /\ 0.0 ]
  , lead "Telephone Ring" [ "wave" /\ 3.0 , "bright" /\ 127.0 , "bright2" /\ 127.0 , "fb" /\ 0.0 , "am" /\ 1.0 , "lfo0" /\ 16.0 , "lfo1" /\ 0.0 , "lfo2" /\ 24.0 ]
  , nfx "Helicopter" [ "ar" /\ 20.0 , "mul" /\ 1.0 , "am" /\ 1.0 , "lfo0" /\ 12.0 , "lfo1" /\ 0.0 , "lfo2" /\ 20.0 ]
  , nfx "Applause" [ "ar" /\ 10.0 , "dr" /\ 2.0 , "sl" /\ 4.0 , "mul" /\ 9.0 , "mod" /\ 0.0 , "am" /\ 1.0 , "lfo0" /\ 7.0 , "lfo1" /\ 0.0 , "lfo2" /\ 8.0 ]
  , perc "Gunshot" [ "noise" /\ 0.0 , "ndr" /\ 9.0 , "dr" /\ 14.0 , "mod" /\ 127.0 , "tl" /\ 127.0 ]
  ]

-- | 拡張音色 (128〜159)。GM にない音色を足したもの
ext :: Array Patch
ext =
  let
    xs =
      [ gm 4 (keys "DX E.Piano" [ "bright" /\ 44.0 , "mul" /\ 14.0 , "mdr" /\ 12.0 , "bright2" /\ 26.0 , "mul2" /\ 1.0 , "fb" /\ 0.0 , "dr" /\ 4.0 , "ks" /\ 2.0 ])
      , gm 4 (keys "Tine Piano" [ "bright" /\ 34.0 , "mul" /\ 15.0 , "mdr" /\ 14.0 , "bright2" /\ 30.0 , "fb" /\ 1.0 , "dr" /\ 5.0 , "dt" /\ 2.0 ])
      , gm 0 (keys "FM Grand" [ "bright" /\ 24.0 , "mul" /\ 1.0 , "mdr" /\ 7.0 , "bright2" /\ 40.0 , "mul2" /\ 7.0 , "fb" /\ 3.0 , "dr" /\ 5.0 ])
      , gm 14 (mallet "FM Bell" [ "mul" /\ 3.0 , "cmul" /\ 1.0 , "bright" /\ 22.0 , "dr" /\ 4.0 , "mul2" /\ 9.0 , "dt" /\ 3.0 ])
      , gm 98 (mallet "Glass Harp" [ "mul" /\ 2.0 , "cmul" /\ 2.0 , "bright" /\ 36.0 , "dr" /\ 3.0 , "mul2" /\ 5.0 ])
      , gm 8 (mallet "Toy Piano" [ "mul" /\ 7.0 , "cmul" /\ 1.0 , "bright" /\ 26.0 , "dr" /\ 8.0 , "mul2" /\ 13.0 ])
      , gm 12 (mallet "Wood Mallet" [ "mul" /\ 5.0 , "cmul" /\ 1.0 , "bright" /\ 30.0 , "dr" /\ 12.0 , "mdr" /\ 18.0 ])
      , gm 7 (keys "Digital Clav" [ "bright" /\ 14.0 , "mul" /\ 3.0 , "mdr" /\ 8.0 , "bright2" /\ 20.0 , "mul2" /\ 5.0 , "fb" /\ 6.0 , "dr" /\ 8.0 , "sl" /\ 8.0 ])
      , gm 38 (bass "FM Bass" [ "bright" /\ 14.0 , "fb" /\ 7.0 , "mdr" /\ 10.0 , "mul2" /\ 1.0 , "bright2" /\ 30.0 ])
      , gm 32 (bass "Wood Bass FM" [ "bright" /\ 30.0 , "fb" /\ 3.0 , "mdr" /\ 13.0 , "dr" /\ 8.0 , "sr" /\ 4.0 , "mul2" /\ 4.0 ])
      , gm 39 (bass "Rubber Bass" [ "bright" /\ 22.0 , "fb" /\ 4.0 , "mdr" /\ 6.0 , "mul" /\ 0.0 , "bright2" /\ 46.0 ])
      , gm 81 (lead "Sync Lead" [ "bright" /\ 10.0 , "fb" /\ 5.0 , "mul2" /\ 5.0 , "bright2" /\ 22.0 , "vib" /\ 6.0 ])
      , gm 80 (lead "Hollow Lead" [ "bright" /\ 30.0 , "fb" /\ 2.0 , "mul" /\ 2.0 , "cmul" /\ 1.0 , "bright2" /\ 40.0 , "vib" /\ 8.0 ])
      , gm 62 (brass "Brass Lead" [ "ar" /\ 22.0 , "bright" /\ 18.0 , "fb" /\ 6.0 , "vib" /\ 6.0 ])
      , gm 78 (lead "Whistle Lead" [ "bright" /\ 60.0 , "fb" /\ 0.0 , "bright2" /\ 70.0 , "vib" /\ 12.0 , "ar" /\ 20.0 ])
      , gm 81 (lead "Solo Synth" [ "wave" /\ 4.0 , "bright" /\ 34.0 , "bright2" /\ 60.0 , "fb" /\ 3.0 , "dt" /\ 4.0 , "vib" /\ 9.0 ])
      , gm 80 (chip "Chip Square" [ "vib" /\ 0.0 ])
      , gm 80 (chip "Chip Pulse" [ "mod" /\ 30.0 , "mmul" /\ 2.0 , "wave" /\ 3.0 ])
      , gm 80 (chip "Chip Triangle" [ "wave" /\ 2.0 , "tl" /\ 0.0 ])
      , gm 81 (chip "Chip Saw" [ "wave" /\ 4.0 , "tl" /\ 0.0 ])
      , gm 38 (chip "Chip Bass" [ "wave" /\ 3.0 , "dr" /\ 6.0 , "sl" /\ 3.0 , "tl" /\ 0.0 , "mod" /\ 40.0 , "mmul" /\ 1.0 , "mwave" /\ 3.0 ])
      , gm 80 (chip "Chip Vibrato" [ "vib" /\ 25.0 , "lfo0" /\ 6.0 , "lfo1" /\ 25.0 , "lfo2" /\ 0.0 ])
      , gm 80 (chip "Chip Blip" [ "dr" /\ 14.0 , "sr" /\ 14.0 , "sl" /\ 15.0 , "rr" /\ 12.0 , "pitch0" /\ 12.0 , "pitch1" /\ 0.02 ])
      , gm 127 (chip "Chip Noise" [ "wave" /\ 5.0 , "mul" /\ 10.0 , "dr" /\ 10.0 , "sr" /\ 10.0 , "sl" /\ 15.0 , "tl" /\ 6.0 ])
      , gm 92 (pad "Glass Pad" [ "ar" /\ 7.0 , "mul" /\ 3.0 , "bright" /\ 34.0 , "mul2" /\ 7.0 , "bright2" /\ 44.0 ])
      , gm 89 (pad "Dark Pad" [ "ar" /\ 6.0 , "bright" /\ 40.0 , "rr" /\ 3.0 , "vib" /\ 3.0 ])
      , gm 50 (bowed "Bright Strings" [ "ar" /\ 15.0 , "bright" /\ 20.0 , "fb" /\ 5.0 , "dt" /\ 3.0 , "wave" /\ 4.0 , "bright2" /\ 64.0 ])
      , gm 62 (brass "Analog Brass" [ "ar" /\ 12.0 , "bright" /\ 16.0 , "fb" /\ 6.0 , "dt" /\ 5.0 , "vib" /\ 3.0 ])
      , gm 91 (voice "Space Choir" [ "ar" /\ 7.0 , "rr" /\ 3.0 , "bright" /\ 40.0 , "mul2" /\ 5.0 , "vib" /\ 6.0 ])
      , gm 127 (lead "Laser" [ "wave" /\ 3.0 , "bright" /\ 127.0 , "bright2" /\ 127.0 , "fb" /\ 0.0 , "pitch0" /\ 36.0 , "pitch1" /\ 0.12 , "vib" /\ 0.0 ])
      , gm 122 (nfx "Wind" [ "ar" /\ 10.0 , "rr" /\ 6.0 , "mul" /\ 6.0 , "mod" /\ 2.0 , "am" /\ 1.0 , "lfo0" /\ 0.4 , "lfo1" /\ 0.0 , "lfo2" /\ 12.0 ])
      , gm 96 (mallet "Water Drop" [ "mul" /\ 1.0 , "cmul" /\ 1.0 , "bright" /\ 20.0 , "dr" /\ 10.0 ])
      ]
  in
    -- mallet() は pitch を取らないので、Water Drop だけ後から設定する
    fromMaybe xs (A.modifyAt 31 (_ { pitch = { start: 12.0, time: 0.03 } }) xs)

-- ---- ドラムキット (順番は drumKeys = B S H O C Y T M L P W K F G U N X Q と対応)
drum :: String -> Int -> Int -> Patch -> Patch
drum name note pan patch = patch { name = name, note = note, pan = pan }

-- | ハイハットの音色。cdr は減衰の速さ、crr は消える速さ (クローズ・オープンで値を変える)
hat :: Int -> Int -> Patch
hat cdr crr = mk "" 4 0 [ offOp, offOp, o 31 0 0 crr 0 4 0 15 0 noise 0, o8 31 cdr cdr crr 15 6 0 13 ] defLfo defPitch

-- | タムの共通の土台 (ピッチが下がる音)。音程・定位でハイ・ミッド・ロー・フロアに分ける
tom :: Patch
tom = mk "" 6 0
  [ o8 31 14 14 10 15 44 0 1, o8 31 11 10 10 15 0 0 1, o 31 18 18 12 15 30 0 15 0 noise 0, offOp ]
  defLfo
  { start: 7.0, time: 0.08 }

-- | ドラム音色 18 種 (drumFirst から)
drumPatches :: Array Patch
drumPatches =
  [ drum "Bass Drum" 36 64 (mk "" 6 0 [ o8 31 16 16 10 15 36 0 1, o8 31 11 11 10 15 0 0 1, o 31 24 24 15 15 24 0 15 0 noise 0, offOp ] defLfo { start: 24.0, time: 0.025 })
  , drum "Snare Drum" 55 64 (mk "" 6 0 [ o8 31 16 16 12 15 40 0 1, o8 31 15 15 12 15 6 0 1, o 31 13 13 12 15 2 0 15 0 noise 0, offOp ] defLfo { start: 7.0, time: 0.02 })
  , drum "Closed Hi-Hat" 84 80 (hat 22 15)
  , drum "Open Hi-Hat" 84 80 (hat 10 9)
  , drum "Crash Cymbal" 80 44 (mk "" 4 0 [ o 31 0 0 7 0 6 0 15 0 noise 0, o8 31 7 7 6 15 4 0 9, o 31 0 0 7 0 2 0 15 0 noise 0, o8 31 6 6 6 15 8 0 5 ] defLfo defPitch)
  , drum "Ride Cymbal" 80 88 (mk "" 4 0 [ o8 31 6 6 7 15 26 0 7, o8 31 7 6 7 15 10 0 3, o 31 0 0 7 0 8 0 15 0 noise 0, o8 31 8 7 7 15 16 0 13 ] defLfo defPitch)
  , drum "High Tom" 57 52 tom
  , drum "Mid Tom" 52 64 tom
  , drum "Low Tom" 45 76 tom
  , drum "Hand Clap" 64 60 (mk "" 4 0 [ offOp, offOp, o 31 0 0 12 0 0 0 15 0 noise 0, o8 31 14 14 12 15 0 0 3 ] defLfo defPitch)
  , drum "Rim Shot" 72 70 (mk "" 6 0 [ o8 31 20 20 14 15 30 0 3, o8 31 20 20 14 15 4 0 1, o 31 24 24 15 15 18 0 15 0 noise 0, offOp ] defLfo defPitch)
  , drum "Cowbell" 61 56 (mk "" 7 0 [ o 31 12 12 10 15 8 0 2 0 square 0, o 31 12 12 10 15 10 0 3 0 square 0, offOp, offOp ] defLfo defPitch)
  , drum "Floor Tom" 40 84 tom
  , drum "High Conga" 67 40 (mk "" 4 0 [ offOp, offOp, o8 31 16 16 12 15 34 0 1, o8 31 11 11 10 15 0 0 1 ] defLfo { start: 3.0, time: 0.03 })
  , drum "Low Conga" 60 36 (mk "" 4 0 [ offOp, offOp, o8 31 15 15 12 15 34 0 1, o8 31 10 10 10 15 0 0 1 ] defLfo { start: 3.0, time: 0.04 })
  , drum "Tambourine" 88 92 (mk "" 4 0 [ offOp, offOp, o 31 0 0 12 0 6 0 15 0 noise 0, o8 31 15 15 12 15 4 0 11 ] defLfo defPitch)
  , drum "Shaker" 90 100 (mk "" 7 0 [ offOp, offOp, offOp, o 26 19 19 14 15 3 0 15 0 noise 0 ] defLfo defPitch)
  , drum "Claves" 84 28 (mk "" 4 0 [ offOp, offOp, o8 31 22 22 15 15 40 0 3, o8 31 19 19 14 15 0 0 1 ] defLfo defPitch)
  ]

-- | 工場出荷時の音色バンク全体 (メロディ + 拡張 + ドラム)
presetBank :: Array Patch
presetBank = melodic <> ext <> drumPatches
