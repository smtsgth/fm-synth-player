-- | クラシック名曲集: 著作権の切れた (パブリックドメインの) 曲の主題を、旋律と伴奏に編曲したもの。
-- | ハ長調 / イ短調で書き、k (移調) と #key (調号) で原調にしている。
module Songs.Classic (classicSongs) where

type SongEntry = { group :: String, name :: String, mml :: String }

grp :: String
grp = "クラシック名曲 (パブリックドメイン)"

song :: String -> String -> SongEntry
song name mml = { group: grp, name, mml }

classicSongs :: Array SongEntry
classicSongs =
  [ song "運命 第 1 楽章 (ベートーヴェン)"
      """#key -3
A t120 @48 v13 q8 k3 o4
A r8 e8 e8 e8 c2 | r8 d8 d8 d8 <b2 | r8 e8 e8 e8 c2 | r8 d8 d8 d8 <b2 |
A r8 e8 e8 e8 e2 | r8 f8 f8 f8 >d2< | e4 e4 e4 e4 | c1
B @43 v12 q8 k3 o2 l1
B a g a g a a a a
"""
  , song "月光ソナタ 第 1 楽章 (ベートーヴェン)"
      """#key 4
A t54 @0 v10 q8 k4 o4 l12
A [<a >c e]4 | [<a >c e]4 | [<a >c f]4 | [<g b >d]4
B @0 v12 q8 k4 o2 l1
B a a f g
"""
  , song "悲愴ソナタ 第 2 楽章 (ベートーヴェン)"
      """#key -4
A t58 @4 v12 q8 k-4 o4
A e2 g4 e4 | c4. d8 e4 g4 | >c2 <b4 a4 | g2 e2 |
A e2 g4 e4 | c4. d8 e4 g4 | >d2 c4 <b4 | c1
B @0 v9 q8 k-4 o3 l8
B [c g e g c g e g]1 [f >c< a >c< f >c< a >c<]1 [c g e g c g e g]1 [f >c< a >c< f >c< a >c<]1 [c g e g c g e g]1 [f >c< a >c< f >c< a >c<]1 [g >d< b >d< g >d< b >d<]1 [c g e g c g e g]1
"""
  , song "メヌエット ト長調 (ベートーヴェン)"
      """#meter 3/4
#key 1
A t110 @0 v12 q7 k-5 o5
A g2 >c4 | <b4 a4 g4 | a2 >d4 | c4 <b4 a4 | g4 >c4 e4 | d4 c4 <b4 | a2. | g2. |
B @10 v9 q8 k-5 o4 p44
B 'ceg'2. | 'egb'2. | 'dfa'2. | 'fa>d'2. | 'ceg'2. | 'dgb'2. | 'dfa'2. | 'dgb'2.
"""
  , song "トルコ行進曲 (モーツァルト)"
      """#key 0
A t120 @0 v12 q7 o5
A b16 a16 g+16 a16 >c4 r2 | d16 c16 <b16 >c16 e4 r2 | f16 e16 d+16 e16 f16 e16 d+16 e16 b16 a16 g+16 a16 >c4 | e8 c8 <a2 r4
B @0 v9 q8 o3
B [a8 e8 a8 e8 a8 e8 a8 e8]4
"""
  , song "アイネ・クライネ・ナハトムジーク (モーツァルト)"
      """#key 1
A t132 @40 v13 q7 k-5 o4
A g4. d8 g4. d8 | g8 d8 g8 b8 >d2 | c4. <a8 c4. <a8 | c8 <a8 f+8 a8 d2 |
B @48 v10 q8 k-5 o3
B g4 r4 g4 r4 | g4 r4 g4 r4 | f+4 r4 f+4 r4 | f+4 r4 d4 r4
"""
  , song "ピアノソナタ第 16 番 第 1 楽章 (モーツァルト)"
      """A t126 @0 v12 q7 o5
A c4 e8 g8 >c4 <g4 | c8 <b8 a8 g8 f8 e8 d8 c8 | >d4 <g8 b8 >d4 <g4 | d8 c8 <b8 a8 g2 |
B @0 v9 q8 o3 l8
B [c g e g c g e g | c g e g c g e g | d g f g d g f g | d g f g d g f g]1
"""
  , song "おいらは鳥刺し (モーツァルト「魔笛」)"
      """#key 1
A t132 @73 v13 q7 k-5 o5
A d4 d8 d8 d4 b4 | a4 g8 g8 g2 | d4 d8 d8 d4 b4 | a4 g8 g8 g2 |
B @0 v9 q8 k-5 o3 l4
B g d g d | g d g d | g d g d | d g d g
"""
  , song "きらきら星変奏曲 ピアノソナタ K.331 (モーツァルト)"
      """#meter 6/8
#key 3
A t92 @0 v12 q7 k9 o5
A e4 f+8 g+4 a8 | e8 f+8 g+8 a4. | >c+4 <b8 a8 g+8 f+8 | e4. e4. |
B @0 v9 q8 k9 o3 l8
B 'ace'2. | 'ace'2. | 'b>d+f+'2. | 'ace'2.
"""
  , song "G 線上のアリア (バッハ)"
      """#key 2
A t56 @40 v13 q8 k2 o5
A e1 | e2 d4 c4 | <b2. a4 | g+2 a2 | e1 |
B @0 v11 q8 k2 o3
B a4 e4 a4 e4 | f4 c4 f4 c4 | g+4 e4 g+4 e4 | a4 e4 a4 e4 | a4 e4 a4 e4
"""
  , song "主よ、人の望みの喜びよ (バッハ)"
      """#meter 9/8
#key 1
A t66 @68 v12 q7 k-5 o4
A g8 a8 b8 >c4. d4. | <b8 >d8 g8 f+8 e8 d8 c4. | <b4. a4. g4.
B @0 v10 q8 k-5 o3 l8
B [g d g b d b g d g]3
"""
  , song "トッカータとフーガ ニ短調 (バッハ)"
      """#key -1
A t80 @19 v13 q8 k5 o5
A a16 g16 a2. r8 | g16 f16 e16 d16 c+4 d2 | r1
B @19 v12 q8 k5 o3
B a1 | r1 | d1
"""
  , song "平均律クラヴィーア曲集 第 1 番 プレリュード (バッハ)"
      """A t72 @46 v11 q8 o4 l16
A [c e g >c e<g >c e< c e g >c e<g >c e<]2 [c d a >d f< a >d f< c d a >d f< a >d f<]2
B @0 v10 q8 o2
B c1 | c2 d2 | c1 | d1
"""
  , song "ゴルトベルク変奏曲 アリア (バッハ)"
      """#meter 3/4
#key 1
A t60 @0 v12 q8 k-5 o5
A d2. | b4. a8 g4 | f+4 g4 a4 | d2 r4 | g4 b4 >d4 | c+4. <b8 a4 | g2. | f+2. |
B @0 v10 q8 k-5 o3
B g2. | e2. | d2. | d2. | g2. | e2. | d2. | d2.
"""
  , song "小フーガ ト短調 (バッハ)"
      """#key -2
A t96 @19 v12 q7 k-2 o4
A e2 >e4 d4 | c4 <b4 a4 g+4 | a2 e2 | >c2 d2 | e2 <e2 | >f2 a2 | g+2 e2 | a1
B @19 v10 q7 k-2 o3
B r1 | r1 | a2 e4 a4 | g+4 e4 b2 | a1 | a1 | e1 | a1
"""
  , song "無伴奏チェロ組曲 第 1 番 プレリュード (バッハ)"
      """#key 1
A t84 @43 v12 q8 k-5 o3 l16
A [g d b d b d b d g d b d b d b d | g c a c a c a c g c a c a c a c]2
"""
  , song "バディネリ (バッハ)"
      """#key 2
A t140 @73 v13 q7 k2 o5
A e8 a8 g+8 a8 e8 a8 b8 >c8< | b8 >c8 d8 c8 <b8 a8 g+8 a8 | e8 a8 g+8 a8 e8 a8 b8 >c8< | b4 g+4 a4 r4 |
B @0 v10 q8 k2 o3 l8
B a e a e a e a e | g+ e g+ e a e a e | a e a e a e a e | e g+ e g+ a e a r
"""
  , song "インヴェンション 第 1 番 (バッハ)"
      """A t88 @0 v12 q8 o4 l16
A r c d e f d e c g8 >c8< b8 g8 | >c <g a b >c <b >c d e8 c8 <g8 >e8<
B @0 v10 q8 o3 l8
B r1 | c g e g c g e g
"""
  , song "目覚めよと呼ぶ声あり (バッハ)"
      """#key -3
A t70 @19 v12 q7 k3 o4
A c4 c4 e4 e4 | g4 g4 >c2 | <b4 a4 g4 f4 | e2 d2 | c1
B @19 v10 q8 k3 o3
B c2 g2 | c2 e2 | g2 d2 | g2 g2 | c1
"""
  , song "四季「春」第 1 楽章 (ヴィヴァルディ)"
      """#key 2
A t112 @40 v13 q7 k4 o5
A e4. e8 e4 e4 | e4 e8 e8 e2 | e4. e8 e4 e4 | e4 e8 e8 e2 |
A d16 e16 d16 e16 d16 e16 d16 e16 c4. r8 | c16 d16 c16 d16 c16 d16 c16 d16 <b4. r8
B @48 v10 q8 k4 o3
B e4 e4 e4 e4 | e4 e4 e4 e4 | e4 e4 e4 e4 | e4 e4 e4 e4 | a4 a4 a4 a4 | g4 g4 g4 g4
"""
  , song "四季「冬」第 1 楽章 (ヴィヴァルディ)"
      """#key -1
A t120 @40 v13 q7 k5 o5
A <a4 a4 a8 g8 a8 >c8< | b4 b4 b8 a8 b8 >d8 | c4 <a4 >c4 e4 | d4 b4 d4 f4 |
B @43 v11 q8 k5 o2
B a4 a4 a4 a4 | g4 g4 g4 g4 | a4 a4 a4 a4 | g4 g4 g4 g4
"""
  , song "ハレルヤ (ヘンデル「メサイア」)"
      """#key 2
A t120 @68 v13 q7 k2 o5
A c4 c4 c4 c4 | c4 c4 c2 | c4 d4 e4 c4 | d2 <b2 | >c4 c4 c4 c4 | c4 c4 c2 | d4 e4 f4 d4 | c1
B @0 v11 q8 k2 o3
B c4 g4 c4 g4 | c4 g4 c4 g4 | a4 e4 a4 e4 | g4 d4 g4 d4 | c4 g4 c4 g4 | c4 g4 c4 g4 | f4 c4 f4 c4 | c1
"""
  , song "オンブラ・マイ・フ (ヘンデル)"
      """#meter 3/4
#key -1
A t60 @68 v12 q8 k5 o4
A c2 d4 | e2 f4 | g2. | e2 c4 | d2 e4 | f2. | e2 d4 | c2. |
B @48 v9 q8 k5 o3
B 'ceg'2. | 'ceg'2. | 'ceg'2. | 'ceg'2. | 'g>df'2. | 'g>df'2. | 'g>df'2. | 'ceg'2.
"""
  , song "見よ、勇者は帰る (ヘンデル)"
      """#key -3
A t116 @56 v13 q7 k5 o4
A g4 g4 >c4 c4 | d4 d4 e2 | f4 e4 d4 c4 | d2 g2 | c1
B @56 v10 q8 k5 o3
B c4 g4 c4 g4 | g4 d4 c4 g4 | f4 c4 g4 c4 | g2 g2 | c1
"""
  , song "サラバンド (ヘンデル)"
      """#meter 3/4
#key -1
A t58 @46 v12 q8 k5 o4
A a2 a4 | b2 >c4 | d2. | c2 <b4 | a2 g+4 | a2 e4 | f2 e4 | e2. |
B @43 v10 q8 k5 o2
B a2. | g+2. | f2. | e2. | a2. | c2. | d2. | e2.
"""
  , song "驚愕交響曲 第 2 楽章 (ハイドン)"
      """#key 1
A t100 @40 v10 q7 k-5 o4
A c4 c4 e4 e4 | g4 g4 e2 | f4 f4 d4 d4 | b4 b4 g2 | c4 c4 e4 e4 | g4 g4 >c2 |
B @43 v10 q8 k-5 o2
B c4 r4 c4 r4 | c4 r4 c4 r4 | g4 r4 g4 r4 | g4 r4 g4 r4 | c4 r4 c4 r4 | c4 r4 c4 r4
"""
  , song "神よ、皇帝フランツを守り給え (ハイドン)"
      """#key 1
A t90 @56 v13 q7 k-5 o4
A g4 >c4 c4 <b4 | a4 g4 f+4 g4 | b4 >c4 d4 e4 | d2 c2 |
B @56 v10 q8 k-5 o3
B g4 e4 f4 g4 | c4 b4 d4 g4 | g4 e4 d4 c4 | g2 g2
"""
  , song "セレナーデ (ハイドン)"
      """#key -1
A t66 @40 v12 q8 k5 o4
A c1 | f4. e8 d4 c4 | d4. e8 f2 | g4. f8 e4 d4 | c1
B @0 v9 q7 k5 o3 l8
B [r4 c g c g c g]5
"""
  , song "アヴェ・マリア (シューベルト)"
      """#meter 6/8
#key -2
A t60 @73 v12 q8 k-2 o4
A g4. >c4. | e4. d4 c8 | <b4. g4. | g2. | a4. >c4. | f4. e4 d8 | c2. |
B @46 v10 q8 k-2 o3 l8
B [c g >c< g >c< g c g >c< g >c< g]3 c g >c< g >c< g
"""
  , song "セレナーデ「白鳥の歌」(シューベルト)"
      """#key -1
A t72 @71 v12 q7 k5 o4
A e4 e4 e4 d4 | c2 r4 e4 | e4 e4 e4 d4 | c2 r4 e4 | f4 e4 d4 c4 | d2. r4 |
B @0 v10 q8 k5 o3 l8
B [a e >c< e a e >c< e]6
"""
  , song "軍隊行進曲 (シューベルト)"
      """#key -2
A t126 @56 v13 q7 k-2 o5
A g4 g8 g8 g4 f+8 g8 | a4 g4 g4 r4 | f+4 f+8 f+8 f+4 e8 f+8 | g4 d4 d4 r4 |
B @56 v11 q8 k-2 o3
B g4 d4 g4 d4 | g4 d4 g4 d4 | d4 a4 d4 a4 | g4 d4 g4 r4
"""
  , song "楽興の時 第 3 番 (シューベルト)"
      """#key -1
A t120 @0 v12 q7 k5 o5
A f4. g8 f4 e4 | d4. e8 d4 c4 | <b4 >c4 d4 e4 | f2 r2 |
B @0 v9 q8 k5 o3 l8
B [d a d a d a d a]4
"""
  , song "未完成交響曲 第 1 楽章 (シューベルト)"
      """#meter 3/4
#key 2
A t92 @68 v12 q8 k2 o4
A c+2 d4 | e2. | e4 e4 d4 | d2 c+4 | <b2 >c+4 | d2. |
B @43 v11 q8 k2 o2
B a2. | a2. | e2. | a2. | e2. | a2.
"""
  , song "野ばら (シューベルト)"
      """#key 1
A t100 @73 v13 q7 k-5 o4
A b4 b8 b8 b4 >d4 | c4 <b8 a8 g4 r4 | b4 b8 b8 b4 >d4 | c4 <b8 a8 g2 |
B @0 v10 q8 k-5 o3 l4
B g d g d | g d g d | g d g d | d g d g
"""
  , song "菩提樹 (シューベルト)"
      """#meter 6/8
#key 3
A t66 @71 v12 q7 k-3 o4
A e4 e8 e8 f8 g8 | a4. a4 r8 | a8 a8 b8 >c4 <b8 | a4. g4. | e4 e8 e8 f8 g8 | a4. a4. |
B @48 v10 q8 k-3 o3
B 'ace'2. | 'ace'2. | 'fa>c'2. | 'ceg'2. | 'ace'2. | 'ace'2.
"""
  , song "トロイメライ (シューマン)"
      """#key 5
A t60 @0 v12 q8 k5 o4
A c2 >f4. e8 | d2 c2 | <a2 >f4 e4 | d1 | c2 >f4. e8 | d2 c2 |
B @46 v9 q8 k5 o3 l8
B [f >c< a >c< f >c< a >c<]6
"""
  , song "楽しき農夫 (シューマン)"
      """#meter 6/8
#key 5
A t120 @0 v12 q7 k5 o4
A g4 g8 g8 g8 g8 | g4. e4. | f4 f8 f8 f8 f8 | f4. d4. |
B @0 v9 q8 k5 o3 l8
B [c g c g c g]2 [b g b g b g]2
"""
  , song "見知らぬ国 (シューマン「子供の情景」)"
      """#key 1
A t90 @0 v11 q8 k-5 o4
A b4 >d4 g4 <b4 | a4 >c4 <f+4 a4 | g4 b4 >d4 <b4 | a2. r4 |
B @46 v8 q8 k-5 o3 l8
B [g d g d g d g d | d a d a d a d a]2
"""
  , song "子犬のワルツ (ショパン)"
      """#meter 3/4
#key -5
A t150 @0 v12 q7 k-4 o5
A g4 f8 e8 d8 c8 | d8 e8 f8 g8 a8 b8 | >c4 <b8 a8 g8 f8 | e8 f8 g8 a8 b8 >c8< |
B @0 v9 q8 k-4 o3
B c4 'ceg'4 'ceg'4 | g4 'bdg'4 'bdg'4 | c4 'ceg'4 'ceg'4 | g4 'bdg'4 'bdg'4
"""
  , song "ノクターン 第 2 番 (ショパン)"
      """#meter 12/8
#key -3
A t60 @4 v12 q8 k3 o4
A g2. a8 g8 f8 e4. | d2. >c8 <b8 a8 g4. | g2. a8 g8 f8 e4. | d2. c8 d8 e8 c4. |
B @0 v9 q8 k3 o2 l8
B [c g >c e< g >c< c g >c e< g >c<]2 [g >d< g b d g< g >d< g b d g<]2
"""
  , song "幻想即興曲 (ショパン)"
      """#key -4
A t138 @0 v12 q8 k-4 o4
A [c+16 e16 g+16 e16 c+16 e16 g+16 e16 c+16 e16 g+16 e16 c+16 e16 g+16 e16 | d16 f+16 a16 f+16 d16 f+16 a16 f+16 e4 r4]2
B @0 v10 q8 k-4 o2 l1
B g+ d g+ d
"""
  , song "別れの曲 (ショパン)"
      """#key 3
A t72 @4 v12 q8 k-3 o4
A e4 f+8 g+8 a4 >c+4 | <b2 a2 | e4 f+8 g+8 a4 >e4 | d2 c+2 |
B @46 v9 q8 k-3 o3
B 'ace'1 | 'e g+b'1 | 'ace'1 | 'ea>d'1
"""
  , song "雨だれの前奏曲 (ショパン)"
      """#meter 4/4
#key -4
A t60 @0 v12 q8 k-4 o4
A e2 e4 e4 | e2 e4 e4 | e2 e4 e4 | e2 e4 e4 |
B @0 v9 q8 k-4 o3 l8
B [c c c c c c c c]4
"""
  , song "葬送行進曲 (ショパン)"
      """#key -3
A t54 @19 v12 q8 k3 o4
A g4. g8 g4 f+4 | g4. g8 g4 f+4 | g4 >c4 d4 e4< | g1 |
B @19 v10 q8 k3 o3
B c4 c4 c4 c4 | c4 c4 c4 c4 | f4 f4 g4 g4 | c1
"""
  , song "前奏曲 第 7 番 (ショパン)"
      """#meter 3/4
#key 3
A t66 @0 v11 q8 k-3 o4
A e4. f8 e8 d8 | c2. | <b4. >c8 <b8 a8 | g2. |
B @0 v8 q8 k-3 o3
B 'ace'2. | 'ace'2. | 'g b>d'2. | 'g b>d'2.
"""
  , song "愛の夢 第 3 番 (リスト)"
      """#meter 9/8
#key -4
A t60 @0 v12 q8 k-4 o5
A e4. c4 e8 >c4.< | b4. g4 b8 >g4.< | a4. f4 a8 >f4.< | e2. r4. |
B @46 v9 q8 k-4 o3 l8
B [c g >c e< g >c< c g >c<]2 [g >d< g b d g< g >d< g<]2
"""
  , song "ラ・カンパネラ (リスト/パガニーニ)"
      """#key -3
A t96 @0 v12 q8 k-3 o5 l16
A g+8 g+ r8 g+ b g+ a g+ e8 r8 | g+8 g+ r8 g+ b g+ a g+ e8 r8 |
B @0 v10 q8 k-3 o2 l8
B [g+ r4 r4 r4]2
"""
  , song "ハンガリー狂詩曲 第 2 番 (リスト)"
      """#key -3
A t84 @4 v12 q7 k3 o4
A e4. f8 e4 d4 | c2. r4 | e4. f8 e4 d4 | c4 <b4 c2 | >d4. e8 d4 c4 | <b2 >e2 |
B @0 v10 q8 k3 o3
B c4 g4 c4 g4 | c4 g4 c4 r4 | a4 e4 a4 e4 | g4 d4 g4 g4 | g4 d4 g4 d4 | e1
"""
  , song "子守唄 (ブラームス)"
      """#meter 3/4
#key -2
A t72 @10 v12 q8 k-2 o4
A e4 e4 g4 | e4 e4 g4 | e4 g4 >c4 | b2. | a4 a4 g4 | f4 f4 e4 | d2. | c2. |
B @46 v8 q8 k-2 o3 l8
B [c g e g c g]4 [d g f g d g]2 [c g e g c g]2
"""
  , song "ハンガリー舞曲 第 5 番 (ブラームス)"
      """#key -1
A t140 @40 v13 q7 k5 o5
A e4 f4 g4 g4 | f4 e4 d4 d4 | e4 e4 e4 f4 | g2 a2 | f2 e2 | d1 |
B @43 v11 q8 k5 o2
B a4 e4 a4 e4 | a4 e4 a4 e4 | a4 e4 a4 e4 | a4 e4 a4 e4 | f4 c4 f4 c4 | g4 d4 g4 d4
"""
  , song "ワルツ 第 15 番 (ブラームス)"
      """#meter 3/4
#key 3
A t120 @0 v12 q7 k-3 o5
A e2 f+4 | g+2 a4 | e2 f+4 | g+2 a4 | >c+4 <b4 a4 | g+4 f+4 e4 |
B @0 v9 q8 k-3 o3
B a4 'ce'4 'ce'4 | e4 'g+b'4 'g+b'4 | a4 'ce'4 'ce'4 | e4 'g+b'4 'g+b'4 | f+4 'a>c+'4 'a>c+'4 | e4 'g+b'4 'ac'4
"""
  , song "交響曲 第 1 番 第 4 楽章 (ブラームス)"
      """A t104 @56 v13 q7 o4
A g4 g4 >c4 c4 | d4 e4 d2 | c4 <b4 a4 g4 | a4 g4 g2 |
B @56 v10 q8 o3
B c4 e4 g4 e4 | f4 g4 b4 g4 | c4 e4 f4 d4 | e2 g2
"""
  , song "交響曲 第 3 番 第 3 楽章 (ブラームス)"
      """#meter 3/8
#key -1
A t76 @69 v12 q8 k5 o4
A c4. | d4. | e4. | f4 e8 | d4. | c4. | <b4. | a4. |
B @46 v9 q8 k5 o3 l8
B [c e g]8
"""
  , song "白鳥の湖 情景 (チャイコフスキー)"
      """#key -1
A t66 @68 v13 q8 k5 o4
A e1 | a2. g8 f8 | e2. d8 c8 | <b1 | >c2 d2 | e2. d8 c8 | <b2 a2 | a1 |
B @46 v9 q8 k5 o3 l8
B [a >e< a >e< a >e< a >e<]4 [g+ >e< g+ >e< g+ >e< g+ >e<]2 [a >e< a >e< a >e< a >e<]2
"""
  , song "花のワルツ (チャイコフスキー)"
      """#meter 3/4
#key 3
A t138 @0 v12 q7 k-3 o5
A g4 e4 c4 | g4 e4 c4 | a4 f4 d4 | g2 r4 |
B @0 v9 q8 k-3 o3
B c4 'egc'4 'egc'4 | c4 'egc'4 'egc'4 | f4 'afd'4 'afd'4 | g4 'gbd'4 'gbd'4
"""
  , song "こんぺいとうの踊り (チャイコフスキー)"
      """#key 3
A t100 @10 v13 q8 k-3 o5
A r8 b8 a8 g8 f8 e8 d8 c8 | <b8 >c8 d8 e8 f8 g8 a8 b8
B @0 v8 q8 k-3 o3 l8
B [r4 c e g c e g]2
"""
  , song "ピアノ協奏曲 第 1 番 (チャイコフスキー)"
      """#key -4
A t96 @0 v13 q8 k-4 o4
A e4 g4 >c4 <g4 | e4 g4 >c4 <g4 | f4 a4 >c4 <a4 | f4 a4 >c4 <a4 |
B @48 v11 q8 k-4 o2
B c1 | c1 | f1 | f1
"""
  , song "トレパーク (チャイコフスキー「くるみ割り人形」)"
      """#key -1
A t160 @40 v13 q7 k5 o5
A a4 a4 a8 g8 f8 e8 | d4 d4 d8 e8 f8 g8 | a4 a4 a8 g8 f8 e8 | d2 d2 |
B @43 v12 q8 k5 o3
B a4 e4 a4 e4 | d4 a4 d4 a4 | a4 e4 a4 e4 | d4 a4 d2
"""
  , song "くるみ割り人形 行進曲 (チャイコフスキー)"
      """#key 2
A t132 @56 v13 q7 k2 o5
A a8 a8 a8 a8 a4 r4 | >c+8 c+8 c+8 c+8 c+4 r4 | <a8 g+8 a8 >c+8 e4 c+4 | <b4 e4 e2 |
B @56 v10 q8 k2 o3
B a4 a4 a4 a4 | a4 a4 a4 a4 | a4 e4 a4 a4 | e4 e4 e2
"""
  , song "眠れる森の美女 ワルツ (チャイコフスキー)"
      """#meter 3/4
#key 2
A t126 @40 v12 q7 k2 o5
A e2 f+4 | g2. | e2 f+4 | g2. | >c2 <b4 | a2 g4 | f+2 e4 | d2. |
B @43 v10 q8 k2 o3
B a4 'ce'4 'ce'4 | g4 'be'4 'be'4 | a4 'ce'4 'ce'4 | g4 'be'4 'be'4 | f4 'a>c'4 'a>c'4 | e4 'g+b'4 'g+b'4 | d4 'f+a'4 'f+a'4 | a4 'f+a'4 'f+a'4
"""
  , song "ユーモレスク (ドヴォルザーク)"
      """#key -2
A t104 @0 v12 q7 k-2 o5
A g8 g8 g8 g8 g4 e4 | f8 e8 d8 c8 d4 g4 | g8 g8 g8 g8 g4 e4 | f8 e8 d8 c8 d4 r4 |
B @0 v10 q8 k-2 o3 l8
B [c g c g c g c g | b g b g d g d g]2
"""
  , song "朝 (グリーグ「ペール・ギュント」)"
      """#meter 6/8
#key 4
A t96 @73 v13 q7 k4 o5
A e4 d8 <b8 >d8 e8 | e4 d8 <b8 >d8 e8 | e8 d8 <b8 >d8 e8 d8 | <b4. b4 r8 |
B @46 v9 q8 k4 o3 l8
B [e b e b e b]4
"""
  , song "ソルヴェイグの歌 (グリーグ)"
      """#key -1
A t66 @69 v12 q8 k5 o4
A a2 a4 g4 | f4 e4 d2 | e2 e4 d4 | c2 d2 | a2 a4 g4 | f4 e4 d2 |
B @46 v9 q8 k5 o3 l8
B [a e a e a e a e]4 [d a d a d a d a]2
"""
  , song "ハバネラ (ビゼー「カルメン」)"
      """#key -1
A t66 @69 v13 q7 k5 o4
A a4 g+8 a8 g+8 a8 g+8 a8 | f4 e8 f8 e8 f8 e8 f8 | d4 c+8 d8 c+8 d8 c+8 d8 | e2 e4 r4 |
B @0 v10 q8 k5 o3 l8
B [a8 r8 e8 a8 r8 e8 a8 e8]4
"""
  , song "闘牛士の歌 (ビゼー「カルメン」)"
      """#key 3
A t108 @56 v13 q7 k-3 o4
A e4 e8 e8 e4 e8 e8 | f+4 e4 d2 | e4 e8 e8 e4 e8 e8 | f+4 e4 d2 |
B @56 v11 q8 k-3 o3
B a4 e4 a4 e4 | g4 d4 g4 d4 | a4 e4 a4 e4 | g4 d4 g4 d4
"""
  , song "アルルの女 メヌエット (ビゼー)"
      """#meter 3/4
#key -1
A t104 @73 v12 q7 k5 o5
A c2 e4 | d2 f4 | e2 d4 | c2. | c2 e4 | d2 f4 | e2 d4 | c2. |
B @46 v9 q8 k5 o3
B c4 'egc'4 'egc'4 | d4 'fad'4 'fad'4 | e4 'gbe'4 'gbe'4 | c4 'egc'4 'egc'4 | c4 'egc'4 'egc'4 | d4 'fad'4 'fad'4 | e4 'gbe'4 'gbe'4 | c4 'egc'4 r4
"""
  , song "白鳥 (サン=サーンス)"
      """#meter 6/4
#key -3
A t54 @69 v13 q8 k-2 o4
A g2 >c2 e2 | d2 c2 <b2 | a2 >c2 f2 | e1. |
B @46 v9 q8 k-2 o3 l8
B [c g e g >c< g e g c g e g]4
"""
  , song "死の舞踏 (サン=サーンス)"
      """#key 3
A t120 @40 v13 q7 k-3 o5
A e4 e4 e4 e4 | e2 e2 | f4 f4 f4 f4 | e2 e2 | d4 d4 d4 d4 | c1 |
B @43 v11 q8 k-3 o3
B a4 e4 a4 e4 | a4 e4 a4 e4 | a4 e4 a4 e4 | a4 e4 a4 e4 | g4 d4 g4 d4 | a1
"""
  , song "月の光 (ドビュッシー)"
      """#meter 9/8
#key -4
A t58 @0 v11 q8 k-4 o4
A g4. e4. c4. | d4. f4. a4. | g4. e4. c4. | e2. r4. |
B @46 v8 q8 k-4 o3
B 'ceg'2. 'ceg'4. | 'dfa'2. 'dfa'4. | 'ceg'2. 'ceg'4. | 'ceg'2. r4.
"""
  , song "夢 (ドビュッシー)"
      """#meter 4/4
#key 3
A t66 @0 v11 q8 k-3 o4
A e2 g4 e4 | c2 e4 c4 | d2 f4 d4 | <b1 |
B @46 v8 q8 k-3 o3 l8
B [c g >c e< g >c< c g]3 [g >d g b< d g< g >d<]1
"""
  , song "アラベスク 第 1 番 (ドビュッシー)"
      """#key 4
A t126 @0 v12 q7 k4 o5 l16
A [e g b g e g b g e g b g e g b g | f+ a >c+ <a f+ a >c+ <a f+ a >c+ <a f+ a >c+ <a]2
B @0 v9 q8 k4 o3 l4
B [e e a a | g g c c]2
"""
  , song "亜麻色の髪の乙女 (ドビュッシー)"
      """#key -4
A t60 @73 v12 q8 k-4 o5
A e4 g4 >c4 <g4 | e4 g4 >c4 <g4 | f4 a4 >c4 <a4 | g2 e2 |
B @46 v8 q8 k-4 o3
B 'ceg'1 | 'ceg'1 | 'fa>c'1 | 'ceg'1
"""
  , song "ジムノペディ 第 1 番 (サティ)"
      """#meter 3/4
#key 2
A t66 @0 v11 q8 k2 o5
A f+2 e4 | d2. | f+2 e4 | d2. | c+4 d4 e4 | f+2. |
B @0 v8 q8 k2 o3
B g4 'bdf+'4 'bdf+'4 | d4 'f+a>c+'4 'f+a>c+'4 | g4 'bdf+'4 'bdf+'4 | d4 'f+a>c+'4 'f+a>c+'4 | e4 'g+b>e'4 'g+b>e'4 | f+4 'a>c+f+'4 'a>c+f+'4
"""
  , song "グノシエンヌ 第 1 番 (サティ)"
      """#meter 3/4
#key 4
A t60 @0 v11 q8 k-1 o4
A e2. | f2 e4 | d2. | e2 g4 | f2. | e2 d4 | c2. | d2. |
B @0 v8 q8 k-1 o3
B a4 'ceg'4 'ceg'4 | a4 'ceg'4 'ceg'4 | g4 'bdg'4 'bdg'4 | a4 'ceg'4 'ceg'4 | f4 'acf'4 'acf'4 | e4 'gbe'4 'gbe'4 | d4 'fad'4 'fad'4 | e4 'g+be'4 'g+be'4
"""
  , song "ボレロ (ラヴェル)"
      """#meter 3/4
#key 0
A t66 @73 v12 q7 o5
A c4. d16 c16 <b16 >c16 d16 c16 | c8 <b8 b8 >c8 <b4 | b8 >c8< b8 g4 e8 | f8 g8 a8 g8 f8 e8 |
B @0 v10 q8 o3
B [c8 c16 c16 c8 c16 c16 c8 c16 c16]4
R v8 l8
R [W16 W16 W8 W16 W16 W8 W16 W16 W8]4
"""
  , song "亡き王女のためのパヴァーヌ (ラヴェル)"
      """#key 1
A t64 @10 v12 q8 k-5 o4
A b4. >c8 d4 e4 | d2 <b2 | a4. b8 >c4 d4 | <b2 g2 |
B @46 v9 q8 k-5 o3 l8
B [g d g b d b g d]4
"""
  , song "熊蜂の飛行 (リムスキー=コルサコフ)"
      """#key -1
A t160 @40 v13 q7 k5 o5 l16
A [a g+ g f+ f e d+ d d+ e f f+ g g+ a g+ | g f+ f e d+ d c+ c <b >c c+ d d+ e f f+]2 a1
B @43 v9 q8 k5 o3 l4
B [a e a e | d a d a]2 a1
"""
  , song "シェヘラザード (リムスキー=コルサコフ)"
      """#key -1
A t80 @40 v13 q8 k5 o4
A e2 f4 e4 | d2 c2 | <b4 >c4 d4 e4 | d1 |
B @56 v10 q8 k5 o3
B a1 | a1 | g1 | a1
"""
  , song "プロムナード (ムソルグスキー「展覧会の絵」)"
      """#meter 5/4
#key -2
A t100 @56 v13 q7 k-2 o4
A g4 a4 b4 >c4 d4 | <g2 c4 e4 d4 | b2 g2 r4 |
B @56 v10 q8 k-2 o3
B g4 f4 e4 d4 c4 | b2 a2 r4 | g2 g2 r4
"""
  , song "禿山の一夜 (ムソルグスキー)"
      """#key -1
A t144 @40 v13 q7 k5 o5 l8
A [a a a a g+ a e r]4
B @43 v12 q8 k5 o3 l4
B [a a a a]4
"""
  , song "韃靼人の踊り (ボロディン)"
      """#key -1
A t110 @68 v13 q8 k5 o4
A e2 e4 f4 | g2 g4 a4 | g2 f4 e4 | d1 |
B @48 v10 q8 k5 o3
B a1 | c1 | b1 | a1
"""
  , song "モルダウ (スメタナ)"
      """#meter 6/8
#key -1
A t108 @73 v13 q8 k5 o4
A e4 f8 g4 a8 | g4 f8 e4 d8 | e4 f8 g4 a8 | g4 f8 e4. |
B @46 v9 q8 k5 o3 l8
B [a e a e a e]4
"""
  , song "フィンランディア (シベリウス)"
      """#key -4
A t76 @56 v13 q8 k-4 o4
A g2 g2 | a2 f2 | g1 | r1 | e2 e2 | f2 d2 | e1 |
B @56 v10 q8 k-4 o3
B c1 | f1 | c1 | r1 | c1 | g1 | c1
"""
  , song "乾杯の歌 (ヴェルディ「椿姫」)"
      """#meter 3/4
#key -3
A t132 @69 v13 q7 k-4 o4
A g2 g4 | >c4. <b8 a4 | g2 e4 | d2 r4 | g2 g4 | >c4. <b8 a4 | g2 e4 | c2. |
B @0 v10 q8 k-4 o3
B c4 'egc'4 'egc'4 | f4 'acf'4 'acf'4 | c4 'egc'4 'egc'4 | g4 'gbd'4 'gbd'4 | c4 'egc'4 'egc'4 | f4 'acf'4 'acf'4 | c4 'egc'4 'dgb'4 | c4 'egc'4 r4
"""
  , song "女心の歌 (ヴェルディ「リゴレット」)"
      """#meter 3/4
#key 2
A t132 @69 v13 q7 k2 o4
A a4. g8 f4 | e2 d4 | e4. d8 c4 | <b2 r4 | a4 >c4 e4 | d2 c4 | <b4 >c4 d4 | c2. |
B @0 v10 q8 k2 o3
B a4 'ce'4 'ce'4 | e4 'g+b'4 'g+b'4 | a4 'ce'4 'ce'4 | e4 'g+b'4 'g+b'4 | a4 'ce'4 'ce'4 | e4 'g+b'4 'g+b'4 | e4 'g+b'4 'g+b'4 | a4 'ce'4 r4
"""
  , song "凱旋行進曲 (ヴェルディ「アイーダ」)"
      """#key -3
A t116 @56 v13 q7 k-4 o4
A g4. g8 g4 g4 | g4. a8 g4 f4 | e4. e8 e4 e4 | e4. f8 e4 d4 | c1 |
B @56 v11 q8 k-4 o3
B c4 g4 c4 g4 | c4 g4 c4 g4 | c4 g4 c4 g4 | g4 d4 g4 d4 | c1
"""
  , song "誰も寝てはならぬ (プッチーニ)"
      """#key 1
A t72 @69 v13 q8 k-5 o4
A e2 f+4 g4 | a2 b4 >c4 | d2 e4 f+4 | g1 |
B @48 v10 q8 k-5 o3
B 'ceg'1 | 'cf a'1 | 'dfa'1 | 'gbd'1
"""
  , song "私のお父さん (プッチーニ)"
      """#meter 3/4
#key -3
A t84 @71 v12 q8 k3 o4
A e2 g4 | c2. | e2 d4 | c2. | d2 f4 | b2. | a2 g4 | g2. |
B @46 v9 q8 k3 o3 l8
B [c g e g c g]4 [d g f g d g]2 [c g e g c g]2
"""
  , song "ウィリアム・テル序曲 (ロッシーニ)"
      """#key 1
A t152 @56 v14 q7 k-5 o5
A d8 d8 d4 d8 d8 d4 | d8 d8 d8 b8 >d4 <b4 | d8 d8 d4 d8 d8 d4 | d8 d8 d8 b8 >g2 |
B @56 v12 q8 k-5 o3
B g4 g4 g4 g4 | g4 g4 g4 g4 | g4 g4 g4 g4 | g2 g2
R v9 l4
R [BH SH BH SH]4
"""
  , song "セビリアの理髪師 序曲 (ロッシーニ)"
      """#key 2
A t138 @40 v13 q7 k2 o5
A f+8 e8 d8 e8 f+4 r4 | e8 d8 c+8 d8 e4 r4 | f+8 e8 d8 e8 f+4 a4 | g4 f+4 e2 |
B @43 v10 q8 k2 o3
B d4 a4 d4 a4 | a4 e4 a4 e4 | d4 a4 d4 a4 | g4 a4 d2
"""
  , song "婚礼の合唱 (ワーグナー)"
      """#key -2
A t88 @56 v13 q8 k-2 o4
A d4. d8 g4 g4 | b4. g8 d2 | d4. d8 g4 g4 | b4. g8 d2 |
B @56 v10 q8 k-2 o3
B g4 d4 g4 d4 | g4 d4 g2 | g4 d4 g4 d4 | g4 d4 g2
"""
  , song "ワルキューレの騎行 (ワーグナー)"
      """#key -2
A t138 @56 v14 q7 k-2 o5
A b8 g8 b4 b8 g8 b4 | >d4. <b8 g4 r4 | b8 g8 b4 b8 g8 b4 | >d4. <b8 g4 r4 |
B @43 v12 q8 k-2 o3
B g4 g4 g4 g4 | d4 d4 g4 g4 | g4 g4 g4 g4 | d4 d4 g4 g4
R v10 l8
R [B r H r S r H r]4
"""
  , song "結婚行進曲 (メンデルスゾーン)"
      """#key 0
A t108 @56 v14 q7 o4
A g4. g8 g4 g4 | c4. <b8 a4 g4 | g4 g4 g4 g4 | >c2 <b2 |
B @56 v11 q8 o3
B c4 g4 c4 g4 | f4 c4 c4 g4 | c4 g4 c4 g4 | g4 d4 g4 g4
R v9 l4
R [B H S H]4
"""
  , song "春の歌 (メンデルスゾーン)"
      """#key -3
A t90 @0 v12 q7 k-4 o5
A g4. e8 g4 >c4< | b4. g8 b4 >d4 | c4. <a8 >c4 e4 | d2 <b2 |
B @0 v9 q8 k-4 o3 l8
B [c g e g c g e g]2 [g >d< b >d< g >d< b >d<]2
"""
  , song "ヴァイオリン協奏曲 ホ短調 (メンデルスゾーン)"
      """#key 1
A t112 @40 v14 q8 k-5 o5
A b4. g8 e4 e4 | e4 >c4 <b4 a4 | b4. g8 e4 e4 | e4 >d4 c4 <b4 |
B @48 v10 q8 k-5 o3
B e4 b4 e4 b4 | a4 e4 a4 e4 | e4 b4 e4 b4 | a4 e4 b4 e4
"""
  , song "美しく青きドナウ (J. シュトラウス II)"
      """#meter 3/4
#key 2
A t126 @40 v13 q7 k2 o4
A d2 f+4 | a2 a4 | >d2 d4 | d2 r4 | <b2 g4 | g2 g4 | >c+2 c+4 | c+2 r4 |
B @0 v10 q8 k2 o3
B d4 'f+a'4 'f+a'4 | d4 'f+a'4 'f+a'4 | d4 'f+a'4 'f+a'4 | d4 'f+a'4 r4 | g4 'bd'4 'bd'4 | g4 'bd'4 'bd'4 | a4 'ce'4 'ce'4 | a4 'ce'4 r4
"""
  , song "ラデツキー行進曲 (J. シュトラウス I)"
      """#key -2
A t128 @56 v14 q7 k-2 o5
A c8 c8 c8 c8 c4 c4 | <g8 g8 g8 g8 g4 g4 | >c8 c8 e8 e8 g4 g4 | f4 d4 g2 |
B @56 v11 q8 k-2 o3
B c4 g4 c4 g4 | c4 g4 c4 g4 | c4 g4 c4 g4 | g4 d4 g2
R v10 l4
R [B S B S]4
"""
  , song "威風堂々 第 1 番 (エルガー)"
      """#key -2
A t90 @56 v14 q8 k-2 o4
A e4. f8 g4 g4 | f4 e4 d4 c4 | e4. f8 g4 g4 | a2 g2 |
B @56 v11 q8 k-2 o3
B c4 g4 c4 g4 | d4 g4 b4 g4 | c4 g4 c4 g4 | f4 d4 g2
"""
  , song "愛の挨拶 (エルガー)"
      """#meter 3/4
#key 1
A t96 @40 v12 q8 k-5 o4
A d2 g4 | b2 >d4 | c2 <a4 | f+2 d4 | g2 b4 | >d2 g4 | f+2 e4 | d2. |
B @0 v9 q8 k-5 o3
B g4 'bd'4 'bd'4 | g4 'bd'4 'bd'4 | d4 'f+a'4 'f+a'4 | d4 'f+a'4 'f+a'4 | g4 'bd'4 'bd'4 | g4 'bd'4 'bd'4 | d4 'f+a'4 'ac'4 | g4 'bd'4 r4
"""
  , song "ホフマンの舟歌 (オッフェンバック)"
      """#meter 6/8
#key -1
A t66 @73 v12 q7 k5 o4
A a4 a8 b4 a8 | g4 g8 a4 g8 | f4 f8 g4 f8 | e4. e4 r8 | a4 a8 >c4 <b8 | a2. |
B @46 v9 q8 k5 o3 l8
B [a >e< a >e< a >e<]3 [g >d< g >d< g >d<]1 [a >e< a >e< a >e<]2
"""
  , song "メヌエット (ボッケリーニ)"
      """#meter 3/4
#key 1
A t104 @40 v12 q7 k-5 o5
A d4 e4 f+4 | g4 f+4 e4 | d4 e4 f+4 | g2. | a4 g4 f+4 | e2 d4 | e4 f+4 g4 | d2. |
B @43 v9 q8 k-5 o3
B g4 d4 d4 | e4 b4 b4 | g4 d4 d4 | g4 d4 d4 | f+4 a4 a4 | e4 b4 b4 | e4 b4 b4 | d4 a4 a4
"""
  ]
