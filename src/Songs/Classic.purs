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
  [ song "小フーガ ト短調 BWV 578 (バッハ) — 主題"
      """#key -2
A t96 @19 v12 q7 k-2 o4
A e2 >e4 d4 | c4 <b4 a4 g+4 | a2 e2 | >c2 d2 | e2 <e2 | >f2 a2 | g+2 e2 | a1
B @19 v10 q7 k-2 o3
B r1 | r1 | a2 e4 a4 | g+4 e4 b2 | a1 | a1 | e1 | a1
"""
  , song "セレナーデ Hob. III:17 (ハイドン) — 主題"
      """#key -1
A t66 @40 v12 q8 k5 o4
A c1 | f4. e8 d4 c4 | d4. e8 f2 | g4. f8 e4 d4 | c1
B @0 v9 q7 k5 o3 l8
B [r4 c g c g c g]5
"""
  , song "ヴァイオリン協奏曲 ホ短調 Op. 64 (メンデルスゾーン) — 主題"
      """#key 1
A t112 @40 v14 q8 k-5 o5
A b4. g8 e4 e4 | e4 >c4 <b4 a4 | b4. g8 e4 e4 | e4 >d4 c4 <b4 |
B @48 v10 q8 k-5 o3
B e4 b4 e4 b4 | a4 e4 a4 e4 | e4 b4 e4 b4 | a4 e4 b4 e4
"""
  , song "威風堂々 第 1 番 Op. 39-1 (エルガー) — 主題"
      """#key -2
A t90 @56 v14 q8 k-2 o4
A e4. f8 g4 g4 | f4 e4 d4 c4 | e4. f8 g4 g4 | a2 g2 |
B @56 v11 q8 k-2 o3
B c4 g4 c4 g4 | d4 g4 b4 g4 | c4 g4 c4 g4 | f4 d4 g2
"""
  ]
