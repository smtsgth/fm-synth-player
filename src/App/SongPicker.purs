-- | タブ付きの曲選択画面。#songSelect (選択の本体) はそのままで、
-- | 「曲を選ぶ…」ボタンから開く一覧画面で選ぶと select の値を変えて change を送る。
module App.SongPicker (Entry, Picker, newPicker, addEntry) where

import Prelude

import Data.Array as A
import Data.Foldable (for_)
import Data.Enum (fromEnum, toEnum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Effect (Effect)
import Effect.Ref as Ref
import Web.Dom as D

type Entry = { group :: String, name :: String, value :: String, reading :: String }

type Picker = { entries :: Ref.Ref (Array Entry) }

-- | グループをまとめるカテゴリ (上段のタブ)。並びはこの配列の順
categories :: Array String
categories = [ "オリジナル", "クラシック名曲・民謡", "バッハ", "古典派 (ベートーヴェン・モーツァルト・ハイドン)", "ロマン派・その他" ]

categoryOf :: String -> String
categoryOf g
  | g == "オリジナル曲" || g == "テスト" = "オリジナル"
  | startsWith "クラシック" g = "クラシック名曲・民謡"
  | startsWith "バッハ" g = "バッハ"
  | g == "ベートーヴェン 弦楽四重奏曲" || g == "モーツァルト" || g == "ハイドン 弦楽四重奏曲" = "古典派 (ベートーヴェン・モーツァルト・ハイドン)"
  | otherwise = "ロマン派・その他"

startsWith :: String -> String -> Boolean
startsWith p g = S.take (S.length p) g == p

-- | 下段のタブに出すグループ名 (カテゴリ名と重なる部分は省く)
subLabel :: String -> String
subLabel g = case S.stripPrefix (Pattern "バッハ ") g of
  Just r -> r
  Nothing -> g

addEntry :: Picker -> String -> String -> String -> String -> Effect Unit
addEntry pk group name reading value = Ref.modify_ (_ `A.snoc` { group, name, value, reading }) pk.entries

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
  active <- Ref.new ""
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
      a <- Ref.read active
      q <- normalize <$> Ref.read filt
      D.setHTML cats ""
      D.setHTML tabs ""
      D.setHTML list ""
      let
        groups = A.nub (map _.group es)
        cat = categoryOf a
        count f = A.length (A.filter f es)
      for_ (A.filter (\c -> A.any (\g -> categoryOf g == c) groups) categories) \c -> do
        b <- D.createElement "button"
        D.setText b (c <> " (" <> show (count (\e -> categoryOf e.group == c)) <> ")")
        D.setClass b "cat" true
        D.setClass b "on" (q == "" && c == cat)
        D.on b "click" \_ -> do
          for_ (A.find (\g -> categoryOf g == c) groups) \g -> Ref.write g active
          Ref.write "" filt
          D.setValue fin ""
          render unit
        D.appendChild cats b
      let sub = A.filter (\g -> categoryOf g == cat) groups
      when (q == "" && A.length sub > 1) $ for_ sub \g -> do
        b <- D.createElement "button"
        D.setText b (subLabel g <> " (" <> show (count (\e -> e.group == g)) <> ")")
        D.setClass b "tab" true
        D.setClass b "on" (g == a)
        D.on b "click" \_ -> do
          Ref.write g active
          render unit
        D.appendChild tabs b
      D.setHidden tabs (q /= "" || A.length sub <= 1)
      let
        words = A.filter (_ /= "") (S.split (Pattern " ") (S.replaceAll (Pattern "\x3000") (Replacement " ") q))
        hit e =
          let hay = normalize e.name <> " " <> normalize e.group <> " " <> e.reading
          in A.all (\w -> S.contains (Pattern w) hay) words
        shown = if q == "" then A.filter (\e -> e.group == a) es else A.filter hit es
      for_ shown \e -> do
        b <- D.createElement "button"
        D.setClass b "song" true
        D.setClass b "cur" (e.value == cur)
        D.setText b (if q == "" then e.name else e.group <> " / " <> e.name)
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
      a <- Ref.read active
      case A.find (\e -> e.value == cur) es of
        Just e -> Ref.write e.group active
        Nothing -> when (a == "") (for_ (A.head es) \e -> Ref.write e.group active)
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
