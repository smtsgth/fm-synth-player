-- | 組み込みの曲名の読み (ひらがな)。tools/make_readings.py で作る。曲を足したら表を直して作り直す
module Songs.Readings (readingOf, composerOf) where

import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Tuple (Tuple(..))

readingOf :: String -> String
readingOf n = fromMaybe "" (Map.lookup n table)

-- | 組み込みの曲の作曲者 (曲選択画面で作曲者ごとにまとめる)
composerOf :: String -> String
composerOf n = fromMaybe "その他" (Map.lookup n composers)

table :: Map.Map String String
table = Map.fromFoldable
  [ Tuple "Blue Shuffle" "ぶるー しゃっふる"
  , Tuple "Bossa de Mar" "ぼさ で まー"
  , Tuple "Castle Theme" "きゃっするてーま"
  , Tuple "Chip Adventure" "ちっぷ あどべんちゃー"
  , Tuple "Dungeon Depths" "だんじょん でぷす"
  , Tuple "Final Boss" "ふぁいなる ぼす"
  , Tuple "Funky Steps" "ふぁんきー すてっぷす"
  , Tuple "Glass Garden" "がらす がーでん"
  , Tuple "Highland Jig" "はいらんど じぐ"
  , Tuple "Island Breeze" "あいらんど ぶりーず"
  , Tuple "Matsuri" "まつり"
  , Tuple "Morning Coffee" "もーにんぐ こーひー"
  , Tuple "Neon Highway" "ねおん はいうぇい"
  , Tuple "Night Drive" "ないと どらいぶ"
  , Tuple "Pixel Quest" "ぴくせる くえすと"
  , Tuple "Rainy Café" "れいにー かふぇ"
  , Tuple "Row, Row, Row Your Boat (アメリカ民謡・輪唱)" "ろー ろー ろー ゆあ ぼーと あめりかみんよう"
  , Tuple "Salsa Picante" "さるさ ぴかんて"
  , Tuple "Space Drift" "すぺーす どりふと"
  , Tuple "Sunset Ballad" "さんせっと ばらーど"
  , Tuple "Techno Pulse" "てくの ぱるす"
  , Tuple "Tin Soldier March" "ぶりきのへいたい まーち"
  , Tuple "Waltz of Lanterns" "わるつ おぶ らんたーんず"
  , Tuple "きよしこの夜 (グルーバー)" "きよしこのよる ぐるーばー"
  , Tuple "きらきら星 (フランス民謡)" "きらきらぼし ふらんすみんよう"
  , Tuple "さくらさくら (日本古謡)" "さくらさくら にほんこよう"
  , Tuple "アメイジング・グレイス (賛美歌)" "あめいじんぐ ぐれいす さんびか"
  , Tuple "エリーゼのために (ベートーヴェン)" "えりーぜのために べーとーべん"
  , Tuple "カノン (パッヘルベル)" "かのん ぱっへるべる"
  , Tuple "グリーンスリーブス (イングランド民謡)" "ぐりーんすりーぶす いんぐらんどみんよう"
  , Tuple "ジングルベル (ピアポント)" "じんぐるべる ぴあぽんと"
  , Tuple "セレナーデ Hob. III:17 (ハイドン) — 主題" "せれなーで はいどん"
  , Tuple "ドラムキット試聴" "どらむきっと しちょう"
  , Tuple "メヌエット ト長調 (ペツォールト)" "めぬえっと とちょうちょう ぺつぉーると"
  , Tuple "ヴァイオリン協奏曲 ホ短調 Op. 64 (メンデルスゾーン) — 主題" "ばいおりん きょうそうきょく めんでるすぞーん"
  , Tuple "全 128 音色めぐり" "ぜん ひゃくにじゅうはち ねいろめぐり"
  , Tuple "和音のテスト" "わおんのてすと"
  , Tuple "天国と地獄 (オッフェンバック)" "てんごくとじごく おっふぇんばっく"
  , Tuple "家路 (ドヴォルザーク「新世界より」)" "いえじ ふるさと どヴぉるざーく"
  , Tuple "山の魔王の宮殿にて (グリーグ)" "やまのまおうのきゅうでんにて ぐりーぐ"
  , Tuple "拡張音色めぐり" "かくちょう ねいろめぐり"
  , Tuple "歓喜の歌 (ベートーヴェン)" "かんきのうた べーとーべん"
  , Tuple "空 (新規)" "から しんき "
  , Tuple "聖者の行進 (アメリカ民謡)" "せいじゃのこうしん あめりかみんよう"
  ]

composers :: Map.Map String String
composers = Map.fromFoldable
  [ Tuple "Blue Shuffle" "オリジナル・テスト"
  , Tuple "Bossa de Mar" "オリジナル・テスト"
  , Tuple "Castle Theme" "オリジナル・テスト"
  , Tuple "Chip Adventure" "オリジナル・テスト"
  , Tuple "Dungeon Depths" "オリジナル・テスト"
  , Tuple "Final Boss" "オリジナル・テスト"
  , Tuple "Funky Steps" "オリジナル・テスト"
  , Tuple "Glass Garden" "オリジナル・テスト"
  , Tuple "Highland Jig" "オリジナル・テスト"
  , Tuple "Island Breeze" "オリジナル・テスト"
  , Tuple "Matsuri" "オリジナル・テスト"
  , Tuple "Morning Coffee" "オリジナル・テスト"
  , Tuple "Neon Highway" "オリジナル・テスト"
  , Tuple "Night Drive" "オリジナル・テスト"
  , Tuple "Pixel Quest" "オリジナル・テスト"
  , Tuple "Rainy Café" "オリジナル・テスト"
  , Tuple "Row, Row, Row Your Boat (アメリカ民謡・輪唱)" "民謡・賛美歌"
  , Tuple "Salsa Picante" "オリジナル・テスト"
  , Tuple "Space Drift" "オリジナル・テスト"
  , Tuple "Sunset Ballad" "オリジナル・テスト"
  , Tuple "Techno Pulse" "オリジナル・テスト"
  , Tuple "Tin Soldier March" "オリジナル・テスト"
  , Tuple "Waltz of Lanterns" "オリジナル・テスト"
  , Tuple "きよしこの夜 (グルーバー)" "グルーバー"
  , Tuple "きらきら星 (フランス民謡)" "民謡・賛美歌"
  , Tuple "さくらさくら (日本古謡)" "民謡・賛美歌"
  , Tuple "アメイジング・グレイス (賛美歌)" "民謡・賛美歌"
  , Tuple "エリーゼのために (ベートーヴェン)" "ベートーヴェン"
  , Tuple "カノン (パッヘルベル)" "パッヘルベル"
  , Tuple "グリーンスリーブス (イングランド民謡)" "民謡・賛美歌"
  , Tuple "ジングルベル (ピアポント)" "ピアポント"
  , Tuple "セレナーデ Hob. III:17 (ハイドン) — 主題" "ハイドン"
  , Tuple "ドラムキット試聴" "オリジナル・テスト"
  , Tuple "メヌエット ト長調 (ペツォールト)" "ペツォールト"
  , Tuple "ヴァイオリン協奏曲 ホ短調 Op. 64 (メンデルスゾーン) — 主題" "メンデルスゾーン"
  , Tuple "全 128 音色めぐり" "オリジナル・テスト"
  , Tuple "和音のテスト" "オリジナル・テスト"
  , Tuple "天国と地獄 (オッフェンバック)" "オッフェンバック"
  , Tuple "家路 (ドヴォルザーク「新世界より」)" "ドヴォルザーク"
  , Tuple "山の魔王の宮殿にて (グリーグ)" "グリーグ"
  , Tuple "拡張音色めぐり" "オリジナル・テスト"
  , Tuple "歓喜の歌 (ベートーヴェン)" "ベートーヴェン"
  , Tuple "空 (新規)" "オリジナル・テスト"
  , Tuple "聖者の行進 (アメリカ民謡)" "民謡・賛美歌"
  ]
