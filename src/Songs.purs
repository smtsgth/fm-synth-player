-- | サンプル曲
-- |   オリジナル: このアプリ用に作曲したもの
-- |   クラシック・民謡: 著作権の切れた (パブリックドメインの) 曲を編曲したもの
module Songs (SongEntry, sampleSongs) where

import Prelude

import Data.Array as A
import Data.Foldable (foldMap)
import Data.Maybe (fromMaybe)
import Songs.Classic (classicSongs)
import Presets (drumFirst, extFirst, patchFamilies, presetBank)

type SongEntry = { group :: String, name :: String, mml :: String }

-- | 曲のグループ名: オリジナル
orig :: String
orig = "オリジナル曲"

-- | 曲のグループ名: パブリックドメインの曲
pd :: String
pd = "クラシック・民謡 (パブリックドメイン)"

-- | 曲のグループ名: テスト用
test :: String
test = "テスト"

-- | 組み込み曲を作る (グループ・曲名・MML)
song :: String -> String -> String -> SongEntry
song group name mml = { group, name, mml }

-- | 音色番号 → 音色名 (音色一覧の曲の説明用)
patchName :: Int -> String
patchName i = fromMaybe "" ((_.name) <$> A.index presetBank i)

-- | 8 音ごとの先頭で、系統名のコメント行を返す (それ以外は空)
family :: Int -> String
family i = if i `mod` 8 == 0 then "; --- " <> fromMaybe "" (A.index patchFamilies (i / 8)) <> "\n" else ""

-- | 全 128 音色を @0 から順番に鳴らす
allPatchesTour :: SongEntry
allPatchesTour = song test "全 128 音色めぐり" $
  "; 全 128 音色を @0 から順番に鳴らします\nA t200 q7 v12 l8\n"
    <> foldMap (\i -> family i <> "A @" <> show i <> " o4 c e g >c< r2  ; @" <> show i <> " " <> patchName i <> "\n") (A.range 0 127)

-- | 拡張音色を順番に鳴らす (和音と単音)
extPatchesTour :: SongEntry
extPatchesTour = song test "拡張音色めぐり" $
  "; 拡張音色 @128〜@159 を順番に鳴らします (和音と単音)\nA t160 q7 v12 l8\n"
    <> foldMap (\i -> family i <> "A @" <> show i <> " o4 'ceg'4 c e g >c< r4  ; @" <> show i <> " " <> patchName i <> "\n") (A.range extFirst (drumFirst - 1))

-- | オリジナル → クラシック・民謡 → クラシック名曲 → テスト の順に並べる
sampleSongs :: Array SongEntry
sampleSongs = A.filter (_.group >>> (_ /= test)) baseSongs <> classicSongs <> A.filter (_.group >>> (_ == test)) baseSongs

-- | アプリに最初から入っている曲 (オリジナル・テスト用。多くの曲は songs/ のファイルから読み込む)
baseSongs :: Array SongEntry
baseSongs =
  [ song orig "Night Drive"
      """; Night Drive (オリジナル) — A マイナーのドライブ曲
A t132 @4 v12 q7 o4 l8
A e4 a b >c4< b a | a4 f a >c4 d c< | g4. e g4 >c4< | b2 a g a b |
A >c4 e d c4< b a | >c4< a >c f4 e d< | >d4 c< b >c< b g b | g+4 b4 >e2< |
A @81 v11
A e4 a b >c4< b a | a4 f a >c4 d c< | g4. e g4 >c4< | b2 a g a b |
A >c4 e d c4< b a | >c4< a >c f4 e d< | >d4 c< b >c< b g b | g+4 b4 >e2< |
B @38 v13 q6 l8
B [ [o2a a o3a o2a]2 [o2f f o3f o2f]2 [o3c c o4c o3c]2 [o2g g o3g o2g]2
B   [o2a a o3a o2a]2 [o2f f o3f o2f]2 [o2g g o3g o2g]2 [o2e e o3e o2e]2 ]2
C @48 v9 q8 o4 l1 p40
C [e f g g e f g g+]2
D @48 v9 q8 o4 l1 p88
D [c c e d c c d e]2
E @48 v8 q8 o3 l1
E [a a g g a a b b]2
F @14 v7 q4 o5 l4 p100
F [r1]8
F e a e a | f a f a | e g e g | d g d g | e a e a | f a f a | d g d g | e g+ e b
R v11 l8
R [BH H H H SH H H H]8
R [BH H SH H BH BH SH H]7 BH H SH H S16 S16 S16 S16 BC4
"""
  , song orig "Pixel Quest"
      """; Pixel Quest (オリジナル) — 矩形波で冒険の始まり
A t150 @80 v11 q6 l8
A [o5 g4 e g >c4< b a | g4 d g b4 a g | a4 e a >c4< b a | f4 a >c d4 c< a |
A  g4 e g >c4 d e | d4 <b g b4 >d4 | c4 <a f a4 >c4 | <b4 >d4 <g2 ]2
B @38 v12 q5 l8
B [ [o2c o3c]4 [o2g o3g]4 [o2a o3a]4 [o2f o3f]4 [o2c o3c]4 [o2g o3g]4 [o2f o3f]4 [o2g o3g]4 ]2
C @80 v6 q5 l16 p90
C [o4 [c e g >c<]4 [<b >d g b]4 [c e a >c<]4 [c f a >c<]4 [c e g >c<]4 [<b >d g b]4 [c f a >c<]4 [<b >d g b]4 ]2
R v10 l8
R [BH H SH H BH BH SH H]16
"""
  , song orig "Neon Highway"
      """; Neon Highway (オリジナル) — シンセウェイブ風、E マイナー
A t118 @81 v11 q7 l8
A [r1]8
A o4 b4. a g4 e4 | e4 g a g4 e4 | d4. e g4 b4 | a2. f+4 |
A b4. a g4 b4 | >c4.< b a4 g4 | b4 a g d4 g4 | f+2. r4 |
B @39 v12 q6 l8
B [ [o2e]8 [o2c]8 [o2g]8 [o2d]8 ]4
C @90 v8 q8 l1 p40
C [o4 g g g f+]4
D @90 v8 q8 l1 p88
D [o4 e e d d]4
E @89 v8 q8 l1
E [o3 b >c< b a]4
F @98 v6 q5 l16 p100
F [r1]8 [o5 [e g b g]4 [e g >c< g]4 [d g b g]4 [d f+ a f+]4 ]2
R v11 l8
R [BH H SH H BH H SH O]16
"""
  , song orig "Rainy Café"
      """; Rainy Café (オリジナル) — 雨の日のジャズ。6 と 12 の組み合わせでスウィング
A t84 @65 v11 q7
A [o4 r4 a6 >c12 e6 d12 c4< | b4 a6 g12 f4 d4 | e2 g6 e12 d4 | c+4 e4 g6 f12 e4 |
A     f4 a6 >c12 d4 c4< | b6 a12 g6 f12 d2 | e6 g12 b6 >d12 c2< | c+2 r2 ]2
B @32 v13 q6
B [o2 l4 d e f f+ g d f <b> c e g a- a e g c+]4
C @4 v7 q6 p44
C [o5 c4 r6 c12 c4 r4 | o4 b4 r6 b12 b4 r4 | b4 r6 b12 b4 r4 | g4 r6 g12 g4 r4]4
D @4 v7 q6
D [o4 a4 r6 a12 a4 r4 | f4 r6 f12 f4 r4 | g4 r6 g12 g4 r4 | e4 r6 e12 e4 r4]4
E @4 v7 q6 p84
E [o4 f4 r6 f12 f4 r4 | d4 r6 d12 d4 r4 | e4 r6 e12 e4 r4 | c+4 r6 c+12 c+4 r4]4
R v9
R [BY4 HY6 Y12 Y4 HY6 Y12]16
"""
  , song orig "Bossa de Mar"
      """; Bossa de Mar (オリジナル) — 海辺のボサノヴァ
A t132 @73 v11 q7 l8
A [o5 e2. d e | g4. e d4 c4 | d2. c d | f4. d <b4 g4> | e2 g4 b4 | a4. g e4 c+4 | d4. f a4 >c4< | b2 r2 ]2
B @32 v13 q6 l8
B [o2 c4. g g2 | c4. g g2 | d4. a a2 | g4. d d2 | e4. b b2 | a4. e e2 | d4. a a2 | g4. d d2]2
C @24 v8 q5 l8 p48
C [o4 b4 r b r b b4 | b4 r b r b b4 | >c4 r c r c c4< | b4 r b r b b4 | >d4 r d r d d4< | >c+4 r c+ r c+ c+4< | >c4 r c r c c4< | b4 r b r b b4]2
D @24 v8 q5 l8 p80
D [o4 e4 r e r e e4 | e4 r e r e e4 | f4 r f r f f4 | f4 r f r f f4 | g4 r g r g g4 | g4 r g r g g4 | f4 r f r f f4 | f4 r f r f f4]2
R v9 l8
R [BH H WH BH BH WH H WH]16
"""
  , song orig "Blue Shuffle"
      """; Blue Shuffle (オリジナル) — A の 12 小節ブルース (シャッフル)
A t112 @65 v12 q7
A [o4 r4 >c6 c+12 e6 c+12 c4< | a2 r2 | r4 >c6 c+12 e6 c+12 c4< | a4 g4 e4 r4 |
A     r4 >c6 d12 f+6 d12 c4< | a2 r2 | r4 >c6 c+12 e6 c+12 c4< | a4 g4 e4 r4 |
A     b4 >d4 e4 d4< | >c4 <a4 f+4 d4 | e6 g12 a2. | r2 b4 g+4 ]2
B @33 v13 q6
B [o2 [a6 >c+12 e6 f+12 a6 f+12 e6 c+12<]4 [d6 f+12 a6 b12 >d6< b12 a6 f+12]2 [a6 >c+12 e6 f+12 a6 f+12 e6 c+12<]2
B     e6 g+12 b6 >c+12 e6 c+12< b6 g+12 d6 f+12 a6 b12 >d6< b12 a6 f+12
B     a6 >c+12 e6 f+12 a6 f+12 e6 c+12< e6 g+12 b6 >c+12 e6 c+12< b6 g+12 ]2
C @18 v7 q5 p44
C [o4 [r4 g6 r12 r4 g6 r12]4 [r4 f+6 r12 r4 f+6 r12]2 [r4 g6 r12 r4 g6 r12]2
C     r4 g+6 r12 r4 g+6 r12 r4 f+6 r12 r4 f+6 r12 r4 g6 r12 r4 g6 r12 r4 g+6 r12 r4 g+6 r12 ]2
D @18 v7 q5 p84
D [o4 [r4 c+6 r12 r4 c+6 r12]4 [r4 c6 r12 r4 c6 r12]2 [r4 c+6 r12 r4 c+6 r12]2
D     r4 d6 r12 r4 d6 r12 r4 c6 r12 r4 c6 r12 r4 c+6 r12 r4 c+6 r12 r4 d6 r12 r4 d6 r12 ]2
R v10
R [BH6 H12 SH6 H12 BH6 H12 SH6 H12]24
"""
  , song orig "Funky Steps"
      """; Funky Steps (オリジナル) — 16 ビートのファンク
A t104 @7 v10 q5 l16
A [o4 e r g r a b r >d r e< r b a r g r | e r g r a b r >d r e< r b a r g r |
A     a r >c+ r e r g r< a r g e r d r c+ | a r >c+ r e r g r< a r g e r d r c+ ]2
B @36 v13 q6
B [o2e8 r16 e16 o3e16 r16 o2d8 e8 r16 g16 r16 a16 r16 b16 | o2e8 r16 e16 o3e16 r16 o2d8 e8 r16 g16 r16 a16 r16 b16 |
B  o2a8 r16 a16 o3a16 r16 o2g8 a8 r16 o3c+16 r16 o2e16 r16 g16 | o2a8 r16 a16 o3a16 r16 o2g8 a8 r16 o3c+16 r16 o2e16 r16 g16 ]2
C @28 v8 q4 l16 p40
C [o4 [r8 g g]8 [r8 g e]8 ]2
D @61 v10 q6 p84
D [o4 r1 | r2 r8 b16 r16 b8 r8 | r1 | r2 r8 >c+16 r16 c+8< r8 ]2
R v10 l16
R [B r H r SH r H B r B H r SH r H H]8
"""
  , song orig "Techno Pulse"
      """; Techno Pulse (オリジナル) — 4 つ打ちテクノ
A t132 @81 v8 q4 l16 p80
A [r1]4 [ [o4 a >c e a<]8 [o4 f a >c f<]4 [o4 g b >d g<]4 ]3
B @39 v12 q4 l8
B [ [r o2a]8 [r o2f]4 [r o2g]4 ]4
C @95 v8 q8 l1 p40
C [r1]8 [o4 e e f d]2
D @95 v7 q8 l1 p88
D [r1]8 [o4 c c c <b]2
E @84 v9 q3 l8
E [r1]8 [o5 a r a r >c r< a r | a r a r >c r< a r | f r f r a r f r | g r g r b r g r]2
R v11 l8
R [B4]16 [B O BP O B O BP O]12
"""
  , song orig "Island Breeze"
      """; Island Breeze (オリジナル) — スチールドラムのレゲエ
A t80 @114 v12 q6 l8
A [o5 e4 g e r c d e | f4 a f r c d f | g4 b g r d e g | a4. g f4 e4 |
A     e4 g e r c d e | f4 a f r c d f | g4 b g r d e g | f4 e d c2 ]2
B @32 v13 q7 l8
B [o2 c4. g r g e r | f4. c r c a r | g4. d r d b r | f4. c r c a r]4
C @27 v8 q3 l8 p44
C [o4 r4 g r r4 g r | r4 a r r4 a r | r4 b r r4 b r | r4 a r r4 a r]4
D @27 v8 q3 l8 p84
D [o4 r4 e r r4 e r | r4 f r r4 f r | r4 g r r4 g r | r4 f r r4 f r]4
R v10 l8
R [H H H H BWH H H H]16
"""
  , song orig "Waltz of Lanterns"
      """; Waltz of Lanterns (オリジナル) — 3 拍子のワルツ
A t150 @11 v12 q7
A [o5 f+2 a4 | a4. g8 f+4 | g2 b4 | a2. | f+2 b4 | g4. f+8 e4 | e4 f+4 g4 | f+2. ]2
B @32 v12 q5
B [o2 d4 r2 | a4 r2 | g4 r2 | a4 r2 | b4 r2 | g4 r2 | a4 r2 | d4 r2]2
C @48 v8 q6 p44
C [o4 r4 a4 a4 | r4 a4 a4 | r4 b4 b4 | r4 >c+4 c+4< | r4 b4 b4 | r4 b4 b4 | r4 >c+4 c+4< | r4 a4 a4]2
D @48 v8 q6 p84
D [o4 r4 f+4 f+4 | r4 f+4 f+4 | r4 g4 g4 | r4 e4 e4 | r4 f+4 f+4 | r4 g4 g4 | r4 e4 e4 | r4 f+4 f+4]2
R v8
R [B4 H4 H4]16
"""
  , song orig "Tin Soldier March"
      """; Tin Soldier March (オリジナル) — 2/4 拍子のおもちゃの行進
A t120 @72 v11 q6 l8
A [o5 g e g >c< | e4 c4 | d e f d | <b4 g4> | g e g >c | <a4 f4 | e d c d | c4 r4 ]2
B @58 v12 q4 l8
B [o2 c r g r | c r g r | g r d r | g r d r | c r g r | f r c r | g r d r | c r g r]2
C @60 v8 q4 l8
C [o4 r e r e | r e r e | r d r d | r d r d | r e r e | r f r f | r d r d | r e r e]2
R v10
R [BS8 S16 S16 S8 S8 | B8 S16 S16 BS8 S8]8
"""
  , song orig "Dungeon Depths"
      """; Dungeon Depths (オリジナル) — 暗い地下迷宮
A t76 @68 v11 q7
A [r1]8
A o4 d4. e8 f4 e4 | d2 <a2> | b-4. a8 g4 f4 | e2. r4 | f4. g8 a4 g4 | f2 d2 | g4 f4 e4 d4 | c+2. r4
B @43 v12 q8 l1
B [o2 d d <b- a]4
C @92 v8 q8 l1 p44
C [o4 f f f e]4
D @92 v7 q8 l1 p84
D [o3 a a b- >c+]4
E @98 v6 q4 l8 p100
E [o6 r2 a r r4 | r1 | r4 f r r2 | r1]4
R v9
R [L4 r4 L8 L8 r4]16
"""
  , song orig "Matsuri"
      """; Matsuri (オリジナル) — 笛と三味線と太鼓のお祭り
A t140 @72 v11 q6 l8
A [o5 a g a >c< a4 g4 | f g a g f4 d4 | c d f g a4 >c4< | a2 g4 r4 |
A     a >c d c< a4 g4 | f g a f g4 f4 | d f g a g f d c | d2. r4 ]2
B @106 v10 q4 l8 p44
B [o4 d a >d< a d a >d< a]16
C @32 v12 q6
C [o2 d4 r8 d8 a4 r4]16
R v11
R [BK8 r8 L8 LK8 B8 K8 M16 M16 TK8]16
"""
  , song orig "Space Drift"
      """; Space Drift (オリジナル) — 宇宙を漂うアンビエント
A t70 @75 v10 q8
A [r1]8 [o5 e2. d4 | d2 <b2> | c2. <a4> | <b1> ]2
B @38 v10 q8 l1
B [o2 f e d c]4
C @88 v8 q8 l1 p40
C [o4 e d c <b]4
D @89 v7 q8 l1 p88
D [o4 c <b a g]4
E @94 v7 q8 l1
E [o3 a g f e]4
F @98 v7 q5 l8 p96
F [r1]4 [o5 f a >c e c< a f e | e g b >d <b g e d | d f a >c< a f d c | c e g b g e c <b> ]3
"""
  , song orig "Castle Theme"
      """; Castle Theme (オリジナル) — チェンバロの 2 声インヴェンション風
A t100 @6 v11 q6 l8
A [o5 d f a f d a >d< a | c+ e a e c+ e g e | f a >d< a f d f a | b- g d g b- >d c< b- |
A     >c< g e g >c e d c< | a f c f a >c< b- a | g b- >d< b- a c+ e g | f4 e c+ d2 ]2
B @6 v10 q6 l4
B [o3 d a f a | <a >e c+ e | d f a f | <g >d <b- >d | c g e g | f c <a >c | <g b- a >c+ | d <a d2> ]2
C @48 v7 q8 l1
C [o4 d c+ d d c c d2 c+2 d]2
"""
  , song orig "Final Boss"
      """; Final Boss (オリジナル) — 激しいロック
A t168 @81 v11 q7 l8
A [o5 b4 >e4 d c <b4 | g a b4 a g f+4 | e4 g4 >c4 <b a | f+2. r4 |
A     b4 >e4 f+ g f+4 | e d <b4 a g b4 | >c4 e4 d4 c4< | d2 f+2 ]2
B @34 v12 q5 l8
B [o2 [e e g e a e b- a]2 c c e c g c a g d d f+ d a d b a]4
C @30 v9 q5 l8 p44
C [o3 [e e g e a e b- a]2 c c e c g c a g d d f+ d a d b a]4
D @62 v8 q8 l1 p84
D [o4 b b >c< a]4
R v11 l8
R [BH H SH BH BH H SH H]15 BSC S S S S16 S16 S16 S16 S C
"""
  , song orig "Sunset Ballad"
      """; Sunset Ballad (オリジナル) — ピアノとヴァイオリンのバラード
A t72 @40 v11 q8
A [o5 e2 d4 c4 | d2 <b4 >d4 | c2 e4 a4 | g2. r4 | a2 g4 f4 | e2 g4 >c4< | d4. e8 f4 a4 | g2. r4 ]2
B @42 v11 q8 l1
B [o3 c <b a g f e d g]2
C @0 v9 q8 l8
C [o3 c g >c e g e c< g | <b >g b >d g d< b g | <a >e a >c e c< a e | <g >e g b >e< b g e |
C     <f >c f a >c< a f c | <e >c e g >c< g e c | <d a >d f a f d <a> | <g >d g b >d< b g d]2
D @49 v7 q8 l1
D [o4 e d c <b> c c d d]2
R v8
R [r1]8 [B4 r8 B8 S4 r4]7 B4 r4 S8 S8 C4
"""
  , song orig "Highland Jig"
      """; Highland Jig (オリジナル) — 6/8 拍子のフィドル・ジグ
A t160 @110 v11 q6 l8
A [o4 a f+ d f+ a >d< | b g d g b >d< | a f+ d e f+ g | a g f+ e d c+ |
A     d f+ a >d c+< b | b g b >d< b g | a f+ d e c+ <a> | d4. d4. ]2
B @32 v12 q6
B [o2 d4. a4. | g4. d4. | d4. a4. | a4. e4. | d4. a4. | g4. d4. | a4. e4. | d4. a4. ]2
C @24 v8 q6 l8 p44
C [o3 d a >d f+ d< a | <g >d g b g d | d a >d f+ d< a | <a >e a >c+< a e |
C     d a >d f+ d< a | <g >d g b g d | <a >e a >c+< a e | d a >d f+ d< a]2
R v9 l8
R [B r H S r H]16
"""
  , song orig "Morning Coffee"
      """#key -1
; Morning Coffee (オリジナル) — ヘ長調。FM エレピの和音とシェイカー
A t92 @128 v10 q6 o4
A [ 'a>cf'4. 'a>cf'8 r4 'a>cf' | 'g>ce'4. 'g>ce'8 r4 'g>ce' | 'a>df'4. 'a>df'8 r4 'a>df' | 'gb->e'4. 'gb->e'8 r4 'gb->e' |
A   'a>cf'4. 'a>cf'8 r4 'a>cf' | 'a>cf'4. 'a>cf'8 r4 'a>cf' | 'fb->d'2 'egb-'2 | 'fa>cf'1 ]2
B @140 v11 q7 p76
B [r1]8
B o5 c4. o4 a8 o5 c4 d8 c8 | o4 a2 r8 g8 a8 o5 c8 | o5 d4. c8 o4 b-4 a4 | o4 g2. r4 |
B o5 c4. o4 a8 o5 c4 f8 e8 | o5 d2 r8 c8 d8 e8 | o5 f4 e8 d8 c4 o4 b-8 g8 | o4 f2. r4 |
C @136 v12 q6
C [ o2 f4. f8 r4 o3 c4 | o2 a4. a8 r4 o3 e4 | o2 b-4. b-8 r4 o3 f4 | o3 c4. c8 r4 o2 g4 |
C   o2 f4. f8 r4 o3 c4 | o2 d4. d8 r4 a4 | o2 g4. g8 o3 c4. c8 | o2 f2. r4 ]2
R v9 l8
R [BX X SX X BX BX SX X]7 BX X SX X BX G16 G16 U16 U16 SC8
R [BX X SX X BX BX SX X]7 BX X SX X BC4 r4
"""
  , song orig "Chip Adventure"
      """#key 1
; Chip Adventure (オリジナル) — ト長調。チップチューン音色 (@144〜) だけで
A t160 @144 v11 q6 l8
A [ o5 d d o4 b o5 d g4 d4 | o5 e d o4 b g b4 o5 e4 | o5 c o4 b a g e4 g4 | o4 a b o5 c d o4 a2 |
A   o5 d d o4 b o5 d g4 a4 | o5 b a g e g4 b4 | o5 a g e c d4 f+4 | o5 g2. r4 ]2
B @146 v13 q5 l8
B [ [o2g o3g]4 [o2e o3e]4 [o2c o3c]4 [o2d o3d]4 [o2g o3g]4 [o2e o3e]4 [o2c o3c]2 [o2d o3d]2 [o2g o3g]4 ]2
C @145 v6 q5 l16 p88
C [ o4 [g b >d< b]4 [e g b g]4 [e g >c< g]4 [f+ a >d< a]4 [g b >d< b]4 [e g b g]4 [e g >c< g]2 [f+ a >d< a]2 [g b >d< b]4 ]2
R v10 l8
R [ BC H SH H BH BH SH H [BH H SH H BH BH SH H]6 BH H SH H S16 S16 S S16 S16 S ]2
"""
  , song orig "Salsa Picante"
      """; Salsa Picante (オリジナル) — イ短調。ピアノのモントゥーノ、コンガ G U、クラベス Q のソン・クラーベ
A t176 @0 v10 q5 l8 o4
A [ ['a>ce' r 'a>ce' 'a>ce' r 'a>ce' r 'a>ce']1 ['a>df' r 'a>df' 'a>df' r 'a>df' r 'a>df']1
A   ['gb>d' r 'gb>d' 'gb>d' r 'gb>d' r 'gb>d']1 ['g>ce' r 'g>ce' 'g>ce' r 'g>ce' r 'g>ce']1
A   ['a>ce' r 'a>ce' 'a>ce' r 'a>ce' r 'a>ce']1 ['a>df' r 'a>df' 'a>df' r 'a>df' r 'a>df']1
A   ['g+b>de' r 'g+b>de' 'g+b>de' r 'g+b>de' r 'g+b>de']1 'a>ce'4 r4 r2 ]2
B @33 v13 q6
B [ r4. o2 a8 r4 a4 | r4. d8 r4 d4 | r4. g8 r4 g4 | r4. o3 c8 r4 c4 | r4. o2 a8 r4 a4 | r4. d8 r4 d4 | r4. e8 r4 e4 | o2 a4 r4 r2 ]2
C @73 v11 q6 p80
C [r1]8
C o5 e4 c8 o4 a8 r8 a8 o5 c8 e8 | o5 f4 d8 o4 a8 r8 a8 o5 d8 f8 | o5 g4. f8 e8 d8 r8 o4 b8 | o5 c2 r8 o4 g8 o5 c8 e8 |
C o5 a4 g8 e8 r8 c8 e8 a8 | o5 f4 e8 d8 r8 o4 a8 o5 d8 f8 | o5 e4 d8 c8 o4 b8 g+8 b8 o5 d8 | o5 c4 o4 a4 r2 |
R v10 l8
R [BKQ G K QU BK G KQ U | BK G KQ U BKQ G K U]8
"""
  , song orig "Glass Garden"
      """#key -3
; Glass Garden (オリジナル) — 変ホ長調のアンビエント。グラスパッドの和音と FM ベル
A t72 @152 v10 q8 o4 l1
A 'e-gb-' 'e-g>c' 'e-a->c' 'dfb-' 'e-gb-' 'e-g>c' 'e-a->c' 'dfb-'
A 'e-a->c' 'dfb-' 'dgb-' 'e-g>c' 'e-a->c' 'dfb-' 'e-gb-' 'e-gb-'
B @131 v8 q6 l8 o5 p84
B [e- g b- g]2 [c e- g e-]2 [c e- a- e-]2 [d f b- f]2 [e- g b- g]2 [c e- g e-]2 [c e- a- e-]2 [d f b- f]2
B [c e- a- e-]2 [d f b- f]2 [d g b- g]2 [c e- g e-]2 [c e- a- e-]2 [d f b- f]2 [e- g b- g]2 e-2. r4
C @35 v12 q8 o2 l1
C e- c a- b- e- c a- b- a- b- g c a- b- e- e-
D @142 v10 q8 p44
D [r1]8 o5 e-2. c4 | d2 f2 | d2. o4 b-4 | o5 c1 | c2 e-2 | f2 d2 | e-1 | e-1
"""
  , song pd "歓喜の歌 (ベートーヴェン)"
      """; 交響曲第 9 番より「歓喜の歌」 (L. v. ベートーヴェン)
A t120 @56 v12 q7 o4 l4
A e e f g | g f e d | c c d e | e4. d8 d2 |
A e e f g | g f e d | c c d e | d4. c8 c2 |
A d d e c | d e8 f8 e c | d e8 f8 e d | c d <g2> |
A e e f g | g f e d | c c d e | d4. c8 c2 |
B @33 v12 q6 o2 l4
B c g c g | g d g d | c g c g | g d g d | c g c g | g d g d | c g c g | g d c2 |
B g d g d | c g c g | g d g d | g d g d | c g c g | g d g d | c g c g | g d c2 |
C @48 v8 q8 o4 l1
C [g]16
D @48 v8 q8 o4 l1
D e d e d e d e d2 e2 d e d d e d e d2 e2
R v9
R [BH4 H4 SH4 H4]15 BH4 H4 SH4 C4
"""
  , song pd "きらきら星 (フランス民謡)"
      """; きらきら星 (フランス民謡)
A t100 @10 v12 q7 o5 l4
A c c g g | a a g2 | f f e e | d d c2 | g g f f | e e d2 |
A g g f f | e e d2 | c c g g | a a g2 | f f e e | d d c2 |
B @32 v11 q6 o2 l2
B c c | f c | f c | g c | c f | c g | c f | c g | c c | f c | f c | g c |
C @46 v9 q8 o4 l8
C c e g e c e g e | c f a f c e g e | c f a f c e g e | <b >d g d c e g e |
C c e g e c f a f | c e g e <b >d g d | c e g e c f a f | c e g e <b >d g d |
C c e g e c e g e | c f a f c e g e | c f a f c e g e | <b >d g d c e g e |
R v7
R [W4 H4 W4 H4]12
"""
  , song pd "さくらさくら (日本古謡)"
      """; さくらさくら (日本古謡) — 琴の調べ
A t72 @107 v13 q8 o4 l4
A a a b2 | a a b2 | a b >c< b | a b8 a8 f2 | e c e f | e e8 c8 <b2> |
A a b >c< b | a b8 a8 f2 | e c e f | e e8 c8 <b2> | a a b2 | a a b2 | e f b8 a8 f | e1 |
B @107 v8 q7 l8 p40
B [o3 a >e a< e a >e a< e]14
C @92 v6 q8 o3 l1
C [a]14
R v8
R [L4 r4 r4 L8 L8]14
"""
  , song pd "グリーンスリーブス (イングランド民謡)"
      """; グリーンスリーブス (イングランド民謡) — 3 拍子
A t100 @73 v12 q8 o4
A a4 | >c2 d4 | e4. f8 e4 | d2< b4 | g4. a8 b4 | >c2< a4 | a4. g+8 a4 | b2 g+4 | e2 a4 |
A >c2 d4 | e4. f8 e4 | d2< b4 | g4. a8 b4 | >c4.< b8 a4 | g+4. f+8 g+4 | a2. |
B @32 v11 q8 o2 l2.
B r4 a c g e a e e a a c g e a e a
C @24 v9 q7 o3 l8
C r4 a >c e a e c< | c g >c e c< g | <g >d g b g d | <e b >e g e< b> | a >c e a e c< |
C <e b >e g+ e< b> | <e b >e g+ e< b> | a >c e a e c< | a >c e a e c< | c g >c e c< g |
C <g >d g b g d | <e b >e g e< b> | a >c e a e c< | <e b >e g+ e< b> | a >c e a e c< |
"""
  , song pd "山の魔王の宮殿にて (グリーグ)"
      """; 「ペール・ギュント」より 山の魔王の宮殿にて (E. グリーグ) — だんだん速く
A t96 @70 v13 q5
A [o3 b8 >c+8 d8 e8 f+8 d8 f+4 | f8 c+8 f4 e8 c8 e4 | <b8 >c+8 d8 e8 f+8 d8 f+8 b8 | a8 f+8 d8 f+8 a2 ]2
A t116 [o3 b8 >c+8 d8 e8 f+8 d8 f+4 | f8 c+8 f4 e8 c8 e4 | <b8 >c+8 d8 e8 f+8 d8 f+8 b8 | a8 f+8 d8 f+8 a2 ]2
A t140 [o3 b8 >c+8 d8 e8 f+8 d8 f+4 | f8 c+8 f4 e8 c8 e4 | <b8 >c+8 d8 e8 f+8 d8 f+8 b8 | a8 f+8 d8 f+8 a2 ]2
A t172 [o3 b8 >c+8 d8 e8 f+8 d8 f+4 | f8 c+8 f4 e8 c8 e4 | <b8 >c+8 d8 e8 f+8 d8 f+8 b8 | a8 f+8 d8 f+8 a2 ]2
C @45 v10 q4 k12
C [o3 b8 >c+8 d8 e8 f+8 d8 f+4 | f8 c+8 f4 e8 c8 e4 | <b8 >c+8 d8 e8 f+8 d8 f+8 b8 | a8 f+8 d8 f+8 a2 ]8
B @32 v12 q4 o2 l4
B [b f+ b f+ | f+ c+ f+ c+ | b f+ b f+ | b f+ b f+]8
R l8
R v7 [B H SH H B B SH H]8 v8 [B H SH H B B SH H]8 v10 [B H SH H B B SH H]8 v12 [B H SH H B B SH H]7 BC S S S S S S S
"""
  , song pd "天国と地獄 (オッフェンバック)"
      """; 「天国と地獄」序曲より ギャロップ (J. オッフェンバック)
A t150 @40 v12 q6 l8
A [o4 c2 d f e d | g4 g4 g a e f | d4 d4 d f e d | c >c <b a g f e d |
A     c2 d f e d | g4 g4 g a e f | d4 d4 d f e d | c <g >d e c4 r4 ]2
B @58 v12 q4 l8
B [o2 c r g r c r g r | c r g r c r g r | g r d r g r d r | c r g r c r g r |
B     c r g r c r g r | c r g r c r g r | g r d r g r d r | g r d r c r r r]2
C @4 v8 q3 l8 p44
C [o4 r e r e r e r e | r e r e r e r e | r d r d r d r d | r e r e r e r e |
C     r e r e r e r e | r e r e r e r e | r d r d r d r d | r d r d r e r r]2
D @4 v7 q3 l8 p84
D [o4 r g r g r g r g | r g r g r g r g | r f r f r f r f | r g r g r g r g |
D     r g r g r g r g | r g r g r g r g | r f r f r f r f | r f r f r g r r]2
R v10 l8
R [BH H SH H BH H SH H]15 BH H SH H BSC r r r
"""
  , song pd "ジングルベル (ピアポント)"
      """; ジングルベル (J. ピアポント)
A t170 @9 v12 q7 o5 l4
A e e e2 | e e e2 | e g c4. d8 | e1 | f f f4. f8 | f e e e8 e8 | e d d e | d2 g2 |
A e e e2 | e e e2 | e g c4. d8 | e1 | f f f f | f e e e8 e8 | g g f d | c1 |
B @32 v12 q6 o2 l4
B c g c g | c g c g | c g c g | c g c g | f c f c | c g c g | d a d a | g d g d |
B c g c g | c g c g | c g c g | c g c g | f c f c | c g c g | g d g d | c g c c |
C @48 v7 q8 o3 l1
C e e e e f e f+ f e e e e f e f e
R v9 l8
R [BH H SH H BH H SH H]15 BH H SH H C2
"""
  , song pd "聖者の行進 (アメリカ民謡)"
      """; 聖者の行進 (アメリカ民謡) — ディキシーランド風
A t132 @56 v12 q7 o4 l4
A r c e f | g1 | r c e f | g1 | r c e f | g2 e2 | c2 e2 | d1 |
A r e e d | c2. c | e2 g g | f1 | r e f g | e2 c2 | d1 | c1 |
B @58 v12 q5 o2 l4
B [c g c g]7 g d g d [c g c g]2 [f c f c]2 [c g c g]2 g d g d c g c g
C @57 v9 q8 o3 l1 p84
C [e]7 d e b- a a e e d e
R v9
R [BH12 r12 H12 SH12 r12 H12]32
"""
  , song pd "アメイジング・グレイス (賛美歌)"
      """; アメイジング・グレイス (賛美歌) — バグパイプで
A t80 @109 v12 q8 o4
A d4 | g2 b8 g8 | b2 a4 | g2 e4 | d2 d4 | g2 b8 g8 | b2 a8 b8 | >d2.< | >d2< b4 |
A >d4.< b8 >d8< b8 | g2 d4 | e4. g8 g8 e8 | d2 d4 | g2 b8 g8 | b2 a4 | g2. | g2
B @43 v11 q8 o2 l2.
B r4 g g c g g d d d g g c g g d g g2
C @52 v8 q8 o3 l2.
C r4 b b >c< b b a a a b b >c< b b a b b2
"""
  , song pd "エリーゼのために (ベートーヴェン)"
      """; エリーゼのために 冒頭 (L. v. ベートーヴェン) — 3/8 拍子
A t66 @0 v12 q7
A [o5 e16 d+16 | e16 d+16 e16 <b16 >d16 c16 | <a8 r16 c16 e16 a16 | b8 r16 e16 g+16 b16 | >c8 r16 <e16 >e16 d+16 |
A     e16 d+16 e16 <b16 >d16 c16 | <a8 r16 c16 e16 a16 | b8 r16 e16 >c16 <b16 | a8 r8 ]2
B @0 v10 q7
B [r8 | r4. | o2a16 o3e16 a16 r16 r8 | o2e16 o3e16 g+16 r16 r8 | o2a16 o3e16 a16 r16 r8 |
B     r4. | o2a16 o3e16 a16 r16 r8 | o2e16 o3e16 g+16 r16 r8 | o2a16 o3e16 a16 r16 ]2
"""
  , song pd "カノン (パッヘルベル)"
      """; カノン (J. パッヘルベル) — 低音の繰り返しの上に声部が重なる
A t80 @40 v11 q8
A r1 r1 r1 r1 [o5 l2 f+ e d c+ < b a b > c+]3
B @42 v12 q8
B [o3 l2 d < a b f+ g d g a]4
C @48 v8 q7 p84
C [r1]8 [o4 l8 d f+ a f+ c+ e a e d f+ b f+ c+ f+ a f+ d g b g d f+ a f+ d g b g c+ e a e]2
D @6 v8 q6 k-12 p44
D [o4 l8 d f+ a f+ c+ e a e d f+ b f+ c+ f+ a f+ d g b g d f+ a f+ d g b g c+ e a e]4
"""
  , song pd "メヌエット ト長調 (ペツォールト)"
      """; メヌエット ト長調 (C. ペツォールト) — チェンバロで
A t120 @6 v12 q6 l8 o4
A >d4< g a b >c | d4 <g4 g4 | >e4 c d e f+ | g4 <g4 g4 | >c4 d c <b a | b4 >c <b a g | f+4 g a b g | a2. |
A >d4< g a b >c | d4 <g4 g4 | >e4 c d e f+ | g4 <g4 g4 | >c4 d c <b a | b4 >c <b a g | a4 b a g f+ | g2. |
B @6 v10 q7 o3 l2.
B g b >c< b a g d f+ g b >c< b a g d g
"""
  , song pd "Row, Row, Row Your Boat (アメリカ民謡・輪唱)"
      """; Row, Row, Row Your Boat (アメリカ民謡) — 3 声の輪唱 (6/8 拍子)
A t150 @73 v11 q7
A [o5 c4. c4. | c4 d8 e4. | e4 d8 e4 f8 | g2. | >c8 c8 c8< g8 g8 g8 | e8 e8 e8 c8 c8 c8 | g4 f8 e4 d8 | c2. ]3 [r2.]4
C @71 v11 q7 p40
C [r2.]2 [o4 c4. c4. | c4 d8 e4. | e4 d8 e4 f8 | g2. | >c8 c8 c8< g8 g8 g8 | e8 e8 e8 c8 c8 c8 | g4 f8 e4 d8 | c2. ]3 [r2.]2
D @70 v11 q7 p88
D [r2.]4 [o3 c4. c4. | c4 d8 e4. | e4 d8 e4 f8 | g2. | >c8 c8 c8< g8 g8 g8 | e8 e8 e8 c8 c8 c8 | g4 f8 e4 d8 | c2. ]3
R v8 l8
R [B r H S r H]28
"""
  , song pd "きよしこの夜 (グルーバー)"
      """#meter 6/8
#key -2
; きよしこの夜 (F. X. グルーバー) — 変ロ長調 (k-2 でハ長調から移調)。オルゴールと弦の和音
A t75 @10 v12 q7 k-2 o5
A g8. a16 g8 e4. | g8. a16 g8 e4. | >d4 d8< b4. | >c4 c8< g4. |
A a4 a8 >c8. <b16 a8 | g8. a16 g8 e4. | a4 a8 >c8. <b16 a8 | g8. a16 g8 e4. |
A >d4 d8 f8. d16 <b8 | >c4. e4. | c8. <g16 e8 g8. f16 d8 | c2.
B @49 v8 q8 k-2 o4 p40
B 'eg>c'2. | 'eg>c'2. | 'dfb'2. | 'eg>c'2. | 'fa>c'2. | 'eg>c'2. | 'fa>c'2. | 'eg>c'2. |
B 'dfb'2. | 'eg>c'2. | 'eg>c'4. 'dfb'4. | 'eg>c'2.
C @46 v11 q8 k-2
C o3 c4. o2 g4. | o3 c4. o2 g4. | o2 g4. o3 d4. | o3 c4. o2 g4. | o2 f4. o3 c4. | o3 c4. o2 g4. | o2 f4. o3 c4. | o3 c4. o2 g4. |
C o2 g4. o3 d4. | o3 c4. o2 g4. | o3 c4. o2 g4. | o3 c2.
"""
  , song pd "家路 (ドヴォルザーク「新世界より」)"
      """#key -5
; 交響曲第 9 番「新世界より」第 2 楽章 ラルゴの主題 (A. ドヴォルザーク) — 変ニ長調 (k1 でハ長調から移調)
A t52 @69 v12 q8 k1 o4
A e4. g8 g2 | e4. d8 c2 | d4 e4 g4 e4 | d2. r4 |
A e4. g8 g2 | e4. d8 c2 | d4 e4 d4 c4 | c2. r4
B @49 v8 q8 k1 o3 p44
B 'g>ce'1 | 'g>ce'1 | 'gb>d'1 | 'gb>d'1 | 'g>ce'1 | 'a>cf'2 'g>ce'2 | 'gb>df'1 | 'g>ce'1
C @43 v11 q8 k1 o2 l1
C c c g g c f2 c2 g c
"""
  , song test "ドラムキット試聴"
      """; ドラムキットの 18 音色と、組み合わせの例
R t100 v12 l4
R B S H O | C2 Y2 | T M L P | W K r2 | F G U N | X Q r2 |
R [BH8 H8 SH8 H8 BH8 BH8 SH8 O8]2 [BY8 Y8 SY8 Y8 BY8 BY8 SPY8 Y8]2
R [BX8 G8 X8 QU8 BX8 G8 QX8 U8]2 [BN8 N8 SN8 N8 BN8 BN8 SN8 N8]
R BH8 T16 T16 M16 M16 L16 L16 F16 F16 BC4.
"""
  , song test "和音のテスト"
      """; 和音 '…' の例。中の > < o はその和音の中だけで有効
A t100 @0 v12 o4 l2
A 'ceg' 'cfa' 'dgb' 'ceg' | 'c>c' '<a>ce' 'fa>c' 'gb>df' | 'egb>e'1 | 'ceg'4&8 'ceg'8 'ceg'4&'ceg'4 r2
"""
  , allPatchesTour
  , extPatchesTour
  , song test "空 (新規)"
      """A t120 @0 v12 o4 l4
A c d e f g a b >c
R l4 [BH H SH H]2
"""
  ]
