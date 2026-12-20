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
classicSongs = []
