-- | クラシック名曲集 (主題の抜粋): 著作権の切れた (パブリックドメインの) 曲の主題を、旋律と伴奏に編曲したもの。
-- | 全曲版は songs/ に置き、選んだときに読み込む (tools/ のスクリプトで作る)。
-- | ハ長調 / イ短調で書き、k (移調) と #key (調号) で原調にしている。
module Songs.Classic (classicSongs) where

type SongEntry = { group :: String, name :: String, mml :: String }

grp :: String
grp = "クラシック名曲 (パブリックドメイン)"

song :: String -> String -> SongEntry
song name mml = { group: grp, name, mml }

classicSongs :: Array SongEntry
classicSongs =
  [ song "メヌエット ト長調 (ベートーヴェン) — 主題"
      """#meter 3/4
#key 1
A t110 @0 v12 q7 k-5 o5
A g2 >c4 | <b4 a4 g4 | a2 >d4 | c4 <b4 a4 | g4 >c4 e4 | d4 c4 <b4 | a2. | g2. |
B @10 v9 q8 k-5 o4 p44
B 'ceg'2. | 'egb'2. | 'dfa'2. | 'fa>d'2. | 'ceg'2. | 'dgb'2. | 'dfa'2. | 'dgb'2.
"""
  , song "おいらは鳥刺し (モーツァルト「魔笛」) — 主題"
      """#key 1
A t132 @73 v13 q7 k-5 o5
A d4 d8 d8 d4 b4 | a4 g8 g8 g2 | d4 d8 d8 d4 b4 | a4 g8 g8 g2 |
B @0 v9 q8 k-5 o3 l4
B g d g d | g d g d | g d g d | d g d g
"""
  , song "主よ、人の望みの喜びよ (バッハ) — 主題"
      """#meter 9/8
#key 1
A t66 @68 v12 q7 k-5 o4
A g8 a8 b8 >c4. d4. | <b8 >d8 g8 f+8 e8 d8 c4. | <b4. a4. g4.
B @0 v10 q8 k-5 o3 l8
B [g d g b d b g d g]3
"""
  , song "小フーガ ト短調 (バッハ) — 主題"
      """#key -2
A t96 @19 v12 q7 k-2 o4
A e2 >e4 d4 | c4 <b4 a4 g+4 | a2 e2 | >c2 d2 | e2 <e2 | >f2 a2 | g+2 e2 | a1
B @19 v10 q7 k-2 o3
B r1 | r1 | a2 e4 a4 | g+4 e4 b2 | a1 | a1 | e1 | a1
"""
  , song "無伴奏チェロ組曲 第 1 番 プレリュード (バッハ) — 主題"
      """#key 1
A t84 @43 v12 q8 k-5 o3 l16
A [g d b d b d b d g d b d b d b d | g c a c a c a c g c a c a c a c]2
"""
  , song "バディネリ (バッハ) — 主題"
      """#key 2
A t140 @73 v13 q7 k2 o5
A e8 a8 g+8 a8 e8 a8 b8 >c8< | b8 >c8 d8 c8 <b8 a8 g+8 a8 | e8 a8 g+8 a8 e8 a8 b8 >c8< | b4 g+4 a4 r4 |
B @0 v10 q8 k2 o3 l8
B a e a e a e a e | g+ e g+ e a e a e | a e a e a e a e | e g+ e g+ a e a r
"""
  , song "四季「春」第 1 楽章 (ヴィヴァルディ) — 主題"
      """#key 2
A t112 @40 v13 q7 k4 o5
A e4. e8 e4 e4 | e4 e8 e8 e2 | e4. e8 e4 e4 | e4 e8 e8 e2 |
A d16 e16 d16 e16 d16 e16 d16 e16 c4. r8 | c16 d16 c16 d16 c16 d16 c16 d16 <b4. r8
B @48 v10 q8 k4 o3
B e4 e4 e4 e4 | e4 e4 e4 e4 | e4 e4 e4 e4 | e4 e4 e4 e4 | a4 a4 a4 a4 | g4 g4 g4 g4
"""
  , song "四季「冬」第 1 楽章 (ヴィヴァルディ) — 主題"
      """#key -1
A t120 @40 v13 q7 k5 o5
A <a4 a4 a8 g8 a8 >c8< | b4 b4 b8 a8 b8 >d8 | c4 <a4 >c4 e4 | d4 b4 d4 f4 |
B @43 v11 q8 k5 o2
B a4 a4 a4 a4 | g4 g4 g4 g4 | a4 a4 a4 a4 | g4 g4 g4 g4
"""
  , song "ハレルヤ (ヘンデル「メサイア」) — 主題"
      """#key 2
A t120 @68 v13 q7 k2 o5
A c4 c4 c4 c4 | c4 c4 c2 | c4 d4 e4 c4 | d2 <b2 | >c4 c4 c4 c4 | c4 c4 c2 | d4 e4 f4 d4 | c1
B @0 v11 q8 k2 o3
B c4 g4 c4 g4 | c4 g4 c4 g4 | a4 e4 a4 e4 | g4 d4 g4 d4 | c4 g4 c4 g4 | c4 g4 c4 g4 | f4 c4 f4 c4 | c1
"""
  , song "オンブラ・マイ・フ (ヘンデル) — 主題"
      """#meter 3/4
#key -1
A t60 @68 v12 q8 k5 o4
A c2 d4 | e2 f4 | g2. | e2 c4 | d2 e4 | f2. | e2 d4 | c2. |
B @48 v9 q8 k5 o3
B 'ceg'2. | 'ceg'2. | 'ceg'2. | 'ceg'2. | 'g>df'2. | 'g>df'2. | 'g>df'2. | 'ceg'2.
"""
  , song "見よ、勇者は帰る (ヘンデル) — 主題"
      """#key -3
A t116 @56 v13 q7 k5 o4
A g4 g4 >c4 c4 | d4 d4 e2 | f4 e4 d4 c4 | d2 g2 | c1
B @56 v10 q8 k5 o3
B c4 g4 c4 g4 | g4 d4 c4 g4 | f4 c4 g4 c4 | g2 g2 | c1
"""
  , song "サラバンド (ヘンデル) — 主題"
      """#meter 3/4
#key -1
A t58 @46 v12 q8 k5 o4
A a2 a4 | b2 >c4 | d2. | c2 <b4 | a2 g+4 | a2 e4 | f2 e4 | e2. |
B @43 v10 q8 k5 o2
B a2. | g+2. | f2. | e2. | a2. | c2. | d2. | e2.
"""
  , song "驚愕交響曲 第 2 楽章 (ハイドン) — 主題"
      """#key 1
A t100 @40 v10 q7 k-5 o4
A c4 c4 e4 e4 | g4 g4 e2 | f4 f4 d4 d4 | b4 b4 g2 | c4 c4 e4 e4 | g4 g4 >c2 |
B @43 v10 q8 k-5 o2
B c4 r4 c4 r4 | c4 r4 c4 r4 | g4 r4 g4 r4 | g4 r4 g4 r4 | c4 r4 c4 r4 | c4 r4 c4 r4
"""
  , song "セレナーデ (ハイドン) — 主題"
      """#key -1
A t66 @40 v12 q8 k5 o4
A c1 | f4. e8 d4 c4 | d4. e8 f2 | g4. f8 e4 d4 | c1
B @0 v9 q7 k5 o3 l8
B [r4 c g c g c g]5
"""
  , song "セレナーデ「白鳥の歌」(シューベルト) — 主題"
      """#key -1
A t72 @71 v12 q7 k5 o4
A e4 e4 e4 d4 | c2 r4 e4 | e4 e4 e4 d4 | c2 r4 e4 | f4 e4 d4 c4 | d2. r4 |
B @0 v10 q8 k5 o3 l8
B [a e >c< e a e >c< e]6
"""
  , song "未完成交響曲 第 1 楽章 (シューベルト) — 主題"
      """#meter 3/4
#key 2
A t92 @68 v12 q8 k2 o4
A c+2 d4 | e2. | e4 e4 d4 | d2 c+4 | <b2 >c+4 | d2. |
B @43 v11 q8 k2 o2
B a2. | a2. | e2. | a2. | e2. | a2.
"""
  , song "ヴァイオリン協奏曲 ホ短調 (メンデルスゾーン) — 主題"
      """#key 1
A t112 @40 v14 q8 k-5 o5
A b4. g8 e4 e4 | e4 >c4 <b4 a4 | b4. g8 e4 e4 | e4 >d4 c4 <b4 |
B @48 v10 q8 k-5 o3
B e4 b4 e4 b4 | a4 e4 a4 e4 | e4 b4 e4 b4 | a4 e4 b4 e4
"""
  , song "威風堂々 第 1 番 (エルガー) — 主題"
      """#key -2
A t90 @56 v14 q8 k-2 o4
A e4. f8 g4 g4 | f4 e4 d4 c4 | e4. f8 g4 g4 | a2 g2 |
B @56 v11 q8 k-2 o3
B c4 g4 c4 g4 | d4 g4 b4 g4 | c4 g4 c4 g4 | f4 d4 g2
"""
  ]
