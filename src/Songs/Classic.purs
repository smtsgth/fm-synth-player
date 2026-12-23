-- | クラシック名曲集 (組み込みの短い編曲版)。
-- | いまは空 (classicSongs = [])。以前あった「主題の抜粋」は、すべて songs/ の全曲版に置き換えたため。
-- | 全曲版は songs/ に置き、選んだときに読み込む (tools/ のスクリプトで MIDI から作る)。
-- | 組み込み曲を足すときの書き方は song name mml (MML は ハ長調 / イ短調で書き、k と #key で原調にする)。
module Songs.Classic (classicSongs, song) where

type SongEntry = { group :: String, name :: String, mml :: String }

grp :: String
grp = "クラシック名曲 (パブリックドメイン)"

song :: String -> String -> SongEntry
song name mml = { group: grp, name, mml }

classicSongs :: Array SongEntry
classicSongs = []
