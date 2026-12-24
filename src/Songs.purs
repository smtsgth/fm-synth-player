-- | サンプル曲
-- |   曲の本体は src/Songs/*.mml、曲の一覧 (分類・曲名・読み・作曲者・並び順) は src/Songs/index.json にある。
-- |   tools/gen_data.mjs がビルドのときにまとめ、src/Songs.js が取り込む。
-- |   音色を順番に鳴らす 2 曲だけは音色の一覧から組み立てるので、ここに書く (一覧では "make" にその名前を指定する)。
-- |
-- |   分類は、オリジナル曲 (このアプリ用に作曲したもの)、クラシック・民謡 (著作権の切れた (パブリックドメインの)
-- |   曲を編曲したもの)、テストの 3 つ。
module Songs (SongEntry, sampleSongs) where

import Prelude

import Data.Array as A
import Data.Foldable (foldMap)
import Data.Maybe (fromMaybe)
import Presets (drumFirst, extFirst, familySize, patchFamilies, presetBank)

-- | 内蔵曲 1 曲 (分類・曲名・MML・曲名の読み・作曲者)
type SongEntry = { group :: String, name :: String, mml :: String, reading :: String, composer :: String }

-- | まとめた一覧の 1 曲。make が "" でなければ、mml の代わりにその名前の曲を組み立てる
type Builtin = { group :: String, name :: String, mml :: String, make :: String, reading :: String, composer :: String }

foreign import builtin :: Array Builtin

-- | テスト用の曲の分類名 (一覧の最後に並べる)
testGroup :: String
testGroup = "テスト"

-- | 音色番号 → 音色名 (音色一覧の曲の説明用)
patchName :: Int -> String
patchName i = fromMaybe "" ((_.name) <$> A.index presetBank i)

-- | 系統 (familySize 音ごと) の先頭で、系統名のコメント行を返す (それ以外は空)
family :: Int -> String
family i = if i `mod` familySize == 0 then "; --- " <> fromMaybe "" (A.index patchFamilies (i / familySize)) <> "\n" else ""

-- | 全 128 音色を @0 から順番に鳴らす
allPatchesTour :: String
allPatchesTour =
  "; 全 128 音色を @0 から順番に鳴らします\nA t200 q7 v12 l8\n"
    <> foldMap (\i -> family i <> "A @" <> show i <> " o4 c e g >c< r2  ; @" <> show i <> " " <> patchName i <> "\n") (A.range 0 127)

-- | 拡張音色を順番に鳴らす (和音と単音)
extPatchesTour :: String
extPatchesTour =
  "; 拡張音色 @128〜@159 を順番に鳴らします (和音と単音)\nA t160 q7 v12 l8\n"
    <> foldMap (\i -> family i <> "A @" <> show i <> " o4 'ceg'4 c e g >c< r4  ; @" <> show i <> " " <> patchName i <> "\n") (A.range extFirst (drumFirst - 1))

-- | アプリに最初から入っている曲 (オリジナル → クラシック・民謡 → テスト の順。多くの曲は songs/ のファイルから読み込む)
sampleSongs :: Array SongEntry
sampleSongs = A.filter (_.group >>> (_ /= testGroup)) songs <> A.filter (_.group >>> (_ == testGroup)) songs
  where
  songs = builtin <#> \s ->
    { group: s.group
    , name: s.name
    , reading: s.reading
    , composer: s.composer
    , mml: case s.make of
        "allPatchesTour" -> allPatchesTour
        "extPatchesTour" -> extPatchesTour
        _ -> s.mml
    }
