-- | タブ付きの曲選択画面。#songSelect (選択の本体) はそのままで、
-- | 「曲を選ぶ…」ボタンから開く一覧画面で選ぶと select の値を変えて change を送る。
-- | 上段のタブは作曲者、下段のタブはその作曲者のグループ (全曲版・名曲の主題など)。
module App.SongPicker (Entry, Picker, newPicker, addEntry) where

import Prelude

import Data.Array as A
import Data.Enum (fromEnum, toEnum)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Effect (Effect)
import Effect.Ref as Ref
import Web.Dom as D

type Entry = { composer :: String, group :: String, name :: String, value :: String, reading :: String }

type Picker = { entries :: Ref.Ref (Array Entry) }

-- | 作曲者のタブの並び (先頭にあるものから)。ここにない作曲者は最後に出てきた順
composerOrder :: Array String
composerOrder =
  [ "オリジナル・テスト", "民謡・賛美歌"
  , "ヴィヴァルディ", "バッハ", "ヘンデル", "ボッケリーニ", "ペツォールト", "パッヘルベル"
  , "ハイドン", "モーツァルト", "ベートーヴェン"
  , "ウェーバー", "ロッシーニ", "シューベルト", "メンデルスゾーン", "ショパン", "シューマン", "クララ・シューマン", "リスト"
  , "ワーグナー", "ヴェルディ", "J. シュトラウス I", "J. シュトラウス II", "オッフェンバック", "ビゼー", "ブラームス"
  , "グルーバー", "ピアポント", "ジョプリン", "スメタナ", "ボロディン", "ムソルグスキー", "チャイコフスキー", "ドヴォルザーク"
  , "リムスキー=コルサコフ", "グリーグ", "サン=サーンス", "エルガー", "プッチーニ", "ドビュッシー", "サティ", "シベリウス", "ラヴェル"
  ]

-- | 作曲者のタブを並べる
orderComposers :: Array String -> Array String
orderComposers cs =
  A.filter (\c -> A.elem c cs) composerOrder <> A.filter (\c -> not (A.elem c composerOrder)) cs

-- | 下段のタブに出すグループ名 (作曲者名と重なる部分は省く)
subLabel :: String -> String -> String
subLabel composer g
  | S.take 7 g == "クラシック名曲" = "名曲の主題 (抜粋)"
  | S.take 6 g == "クラシック・" = "名曲・民謡"
  | g == composer = "全曲版"
  | otherwise = case S.stripPrefix (Pattern (composer <> " ")) g of
      Just r -> r
      Nothing -> g

addEntry :: Picker -> String -> String -> String -> String -> String -> Effect Unit
addEntry pk composer group name reading value = Ref.modify_ (_ `A.snoc` { composer, group, name, value, reading }) pk.entries

-- | カタカナをひらがなにして小文字にそろえる (読みでの絞り込み用)
normalize :: String -> String
normalize = S.toLower >>> SCU.toCharArray >>> map kana >>> SCU.fromCharArray
  where
  kana c =
    let n = fromEnum c
    in if n >= 0x30A1 && n <= 0x30F6 then fromMaybe c (toEnum (n - 0x60)) else c

newPicker :: D.Element -> Effect Picker
newPicker sel = do
  entries <- Ref.new ([] :: Array Entry)
  activeC <- Ref.new ""
  activeG <- Ref.new ""
  filt <- Ref.new ""
  isOpen <- Ref.new false
  dlg <- D.qs "#songDlg"
  cats <- D.qs "#songCats"
  tabs <- D.qs "#songTabs"
  list <- D.qs "#songList"
  fin <- D.qs "#songFilter"
  let
    close :: Effect Unit
    close = do
      Ref.write false isOpen
      D.setHidden dlg true

    render :: Unit -> Effect Unit
    render _ = do
      es <- Ref.read entries
      cur <- D.getValue sel
      ac <- Ref.read activeC
      ag <- Ref.read activeG
      q <- normalize <$> Ref.read filt
      D.setHTML cats ""
      D.setHTML tabs ""
      D.setHTML list ""
      let
        count f = A.length (A.filter f es)
        groupsOf c = A.nub (map _.group (A.filter (\e -> e.composer == c) es))
        sub = groupsOf ac
      for_ (orderComposers (A.nub (map _.composer es))) \c -> do
        b <- D.createElement "button"
        D.setText b (c <> " (" <> show (count (\e -> e.composer == c)) <> ")")
        D.setClass b "cat" true
        D.setClass b "on" (q == "" && c == ac)
        D.on b "click" \_ -> do
          Ref.write c activeC
          for_ (A.head (groupsOf c)) \g -> Ref.write g activeG
          Ref.write "" filt
          D.setValue fin ""
          render unit
        D.appendChild cats b
      when (q == "" && A.length sub > 1) $ for_ sub \g -> do
        b <- D.createElement "button"
        D.setText b (subLabel ac g <> " (" <> show (count (\e -> e.composer == ac && e.group == g)) <> ")")
        D.setClass b "tab" true
        D.setClass b "on" (g == ag)
        D.on b "click" \_ -> do
          Ref.write g activeG
          render unit
        D.appendChild tabs b
      D.setHidden tabs (q /= "" || A.length sub <= 1)
      let
        words = A.filter (_ /= "") (S.split (Pattern " ") (S.replaceAll (Pattern "\x3000") (Replacement " ") q))
        hit e =
          let hay = normalize e.name <> " " <> normalize e.composer <> " " <> normalize e.group <> " " <> e.reading
          in A.all (\w -> S.contains (Pattern w) hay) words
        shown = if q == "" then A.filter (\e -> e.composer == ac && e.group == ag) es else A.filter hit es
      for_ shown \e -> do
        b <- D.createElement "button"
        D.setClass b "song" true
        D.setClass b "cur" (e.value == cur)
        D.setText b (if q == "" then e.name else e.composer <> " / " <> e.name)
        when (e.reading /= "") do
          y <- D.createElement "span"
          D.setText y e.reading
          D.setClass y "yomi" true
          D.appendChild b y
        D.on b "click" \_ -> do
          D.setValue sel e.value
          D.dispatch sel "change"
          close
        D.appendChild list b
      when (A.null shown) do
        p <- D.createElement "p"
        D.setText p "該当する曲がありません"
        D.setClass p "empty" true
        D.appendChild list p

    open :: Effect Unit
    open = do
      es <- Ref.read entries
      cur <- D.getValue sel
      ac <- Ref.read activeC
      case A.find (\e -> e.value == cur) es of
        Just e -> do
          Ref.write e.composer activeC
          Ref.write e.group activeG
        Nothing -> when (ac == "") $ for_ (A.head (orderComposers (A.nub (map _.composer es)))) \c -> do
          Ref.write c activeC
          for_ (A.find (\e -> e.composer == c) es) \e -> Ref.write e.group activeG
      Ref.write "" filt
      D.setValue fin ""
      render unit
      Ref.write true isOpen
      D.setHidden dlg false
      D.focus fin
  D.on' "#btnPickSong" "click" open
  D.on' "#songDlgClose" "click" close
  D.on dlg "click" \e -> when (D.isSameEl (D.evTarget e) dlg) close
  D.on fin "input" \_ -> do
    v <- D.getValue fin
    Ref.write v filt
    render unit
  D.onWindow "keydown" \e -> do
    o <- Ref.read isOpen
    when (o && D.evKey e == "Escape") close
  pure { entries }
