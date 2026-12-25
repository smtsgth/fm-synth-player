-- | 音色の型と定数、アルゴリズム (オペレータのつなぎ方)、プリセット音色バンク
-- |
-- |   @0〜@127   メロディ楽器 128 音色 (GM の並び順に準拠した 16 系統 × 8 音色)
-- |   @128〜@159 拡張音色 32 音色 (FM らしい音・チップチューンなど 4 系統 × 8 音色。gm は MIDI 書き出し時の楽器番号)
-- |   @160〜@177 ドラムキット 18 音色 (MML のリズムトラック R で B S H O C Y T M L P W K F G U N X Q として使う)
-- |
-- | 音色の値は src/Presets.json にある (並び順が音色番号)。tools/gen_data.mjs がビルドのときに確かめてまとめ、Presets.js が取り込む。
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
  , drumKeys
  , extFirst
  , drumFirst
  , drumCount
  , bankSize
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
import Data.Tuple (Tuple)
import Data.Tuple.Nested ((/\))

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

-- | ノイズ波形の番号 (UiText.json の names.waves の最後)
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

-- | 鳴らさないオペレータ (TL を最大にして無音)
offOp :: Op
offOp = { ar: 31, dr: 0, sr: 0, rr: 15, sl: 0, tl: 127, ks: 0, mul: 1, dt: 0, am: false, wave: 0 }

-- | 既定の LFO (5 Hz、効果なし)
defLfo :: Lfo
defLfo = { freq: 5.0, pmd: 0.0, amd: 0.0 }

-- | 既定のピッチエンベロープ (なし)
defPitch :: Pitch
defPitch = { start: 0.0, time: 0.05 }

-- | 工場出荷時の音色バンク全体 (メロディ + 拡張 + ドラムの bankSize 個。値は src/Presets.json)
foreign import presetBank :: Array Patch
