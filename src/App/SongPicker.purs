-- | タブ付きの曲選択画面。#songSelect (選択の本体) はそのままで、
-- | 「曲を選ぶ…」ボタンから開く一覧画面で選ぶと select の値を変えて change を送る。
-- | 上段のタブは作曲者、下段のタブはその作曲者のグループ (全曲版・名曲の主題など)。
-- | 先頭の「曲リスト」タブはプレイリスト (曲を足す・並べ替える・順に連続再生する)。
-- |
-- | このモジュールの中身
-- |   前半: 曲の一覧 (songs/index.json) と、曲リストの保存 (localStorage)・JSON・並べ替え・前後の曲
-- |   中ほど: 再生パネルの曲リスト一覧 (renderLists)
-- |   後半: ダイアログの組み立てと描画 (newPicker → render → renderSongs か renderPlaylist)
-- | 描画は、操作のたびに中身を作り直す方式 (render)。行やボタンの処理は、描いた時点の値を使う
module App.SongPicker (Entry, LibSong, Saved, Picker, parseLibrary, newPicker, addEntry, advance, renderLists, takePending) where

import Prelude

import Data.Array as A
import Data.Argonaut.Core as J
import Data.Argonaut.Parser (jsonParser)
import Foreign.Object as O
import Data.Either (hush)
import Data.Enum (fromEnum, toEnum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Map as Map
import Data.Nullable (toMaybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Util (jsonStringify, jsonStringifyPretty)
import Data.Foldable (for_, lookup)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Effect (Effect)
import Effect.Ref as Ref
import Web.Dom as D
import UiText as Txt

-- | 一覧の 1 曲。value は選択欄 (#songSelect) の値 (曲の番号)、reading は読み (ひらがな)
type Entry = { composer :: String, group :: String, name :: String, value :: String, reading :: String }

-- | 曲の選択の状態 (App が持つ)
type Picker =
  { entries :: Ref.Ref (Array Entry) -- 一覧の全曲 (addEntry で足す。選択欄と同じ並び)
  , keys :: Ref.Ref (Array String) -- 曲リスト (曲の識別子の並び)
  , saved :: Ref.Ref (Array Saved) -- 名前を付けて保存した曲リスト
  , active :: Ref.Ref String -- 順に再生する曲リスト (保存した曲リストの名前。空ならいまの曲リスト)
  , openLists :: Ref.Ref (Array String) -- 再生パネルで曲の一覧を開いている曲リスト (名前。空はいまの曲リスト)
  , pending :: Ref.Ref Boolean -- 曲を読み込んだら再生する
  , sel :: D.Element -- 選択欄 (#songSelect)
  }

-- | songs/index.json の 1 曲: グループ名、曲名、ファイル名 (songs/ の中)、読み、作曲者
type LibSong = { group :: String, name :: String, file :: String, reading :: String, composer :: String }

-- | songs/index.json (曲の一覧) を読む。形が違う要素は飛ばし、無い項目は既定値 (読み = 空、作曲者 = その他)
parseLibrary :: String -> Array LibSong
parseLibrary s = A.mapMaybe one (fromMaybe [] (hush (jsonParser s) >>= J.toArray))
  where
  one j = do
    o <- J.toObject j
    let str k = O.lookup k o >>= J.toString
    group <- str "group"
    name <- str "name"
    file <- str "file"
    pure { group, name, file, reading: fromMaybe "" (str "reading"), composer: fromMaybe Txt.songPicker.otherComposer (str "composer") }

-- | 曲の選択ダイアログの、自分で作る曲リストのタブ名
listTab :: String
listTab = Txt.songPicker.playlistTab

-- | 曲を特定するキー (グループ名とタブ区切りの曲名。曲リストの保存に使う)
keyOf :: Entry -> String
keyOf e = e.group <> "\t" <> e.name

-- | 作業中の曲リストの localStorage のキー
storeKey :: String
storeKey = "fmPlaylist"

-- | 再生パネルで開いている曲リストの localStorage のキー
openStoreKey :: String
openStoreKey = "fmOpenLists"

-- | 文字列の配列を localStorage から読む (壊れていれば空)
loadStrings :: String -> Effect (Array String)
loadStrings key = do
  v <- D.lsGet key
  pure (fromMaybe [] (toMaybe v >>= \s -> hush (jsonParser s) >>= J.toArray >>= traverse J.toString))

-- | 作業中の曲リストを保存する
saveKeys :: Array String -> Effect Unit
saveKeys ks = void (D.lsSet storeKey (jsonStringify ks))

-- | 名前を付けて保存した曲リスト
type Saved = { name :: String, keys :: Array String }

-- | 名前を付けて保存した曲リストの localStorage のキー
savedStoreKey :: String
savedStoreKey = "fmPlaylists"

-- | 名前付きの曲リストを読む (壊れた要素は飛ばす)
loadSaved :: Effect (Array Saved)
loadSaved = do
  v <- D.lsGet savedStoreKey
  pure (fromMaybe [] (toMaybe v >>= \s -> hush (jsonParser s) >>= J.toArray >>= traverse one))
  where
  one j = do
    o <- J.toObject j
    name <- O.lookup "name" o >>= J.toString
    keys <- O.lookup "keys" o >>= J.toArray >>= traverse J.toString
    pure { name, keys }

-- | 名前付きの曲リストを保存する
storeSaved :: Array Saved -> Effect Unit
storeSaved xs = void (D.lsSet savedStoreKey (jsonStringify xs))

-- | ファイル名に使えない文字を除く
fileSafe :: String -> String
fileSafe s0 = S.trim (A.foldl (\s c -> S.replaceAll (Pattern c) (Replacement "_") s) s0 [ "/", "\\", ":", "*", "?", "\"", "<", ">", "|" ])

-- | 曲リストを JSON のテキストにする (曲はグループ名・曲名・作曲者で書く)
playlistJson :: String -> Array Entry -> Array String -> String
playlistJson name es ks = jsonStringifyPretty
  { app: "fm-synth-player"
  , type: "playlist"
  , version: 1
  , name
  , count: A.length ks
  , songs: ks <#> \k -> case A.find (\e -> keyOf e == k) es of
      Just e -> { composer: e.composer, group: e.group, name: e.name }
      Nothing -> case S.split (Pattern "\t") k of
        [ g, n ] -> { composer: "", group: g, name: n }
        _ -> { composer: "", group: "", name: k }
  }

-- | 書き出した曲リストの JSON から曲 (グループ名と曲名) の並びを取り出す
parsePlaylist :: String -> Maybe (Array { group :: String, name :: String })
parsePlaylist s = do
  j <- hush (jsonParser s)
  o <- J.toObject j
  arr <- O.lookup "songs" o >>= J.toArray
  traverse one arr
  where
  one j = do
    o <- J.toObject j
    name <- O.lookup "name" o >>= J.toString
    pure { group: fromMaybe "" (O.lookup "group" o >>= J.toString), name }

-- | i 番目の曲を t 番目の位置へ移す
moveItem :: forall a. Int -> Int -> Array a -> Array a
moveItem i t arr = case A.index arr i of
  Just x -> fromMaybe arr (A.deleteAt i arr >>= A.insertAt t x)
  Nothing -> arr

-- | 並びをランダムに入れ替える (Fisher-Yates)
shuffle :: forall a. Array a -> Effect (Array a)
shuffle arr0 = go (A.length arr0 - 1) arr0
  where
  go i arr
    | i <= 0 = pure arr
    | otherwise = do
        r <- D.random
        let j = Int.floor (r * Int.toNumber (i + 1))
        go (i - 1) (swapAt i j arr)

-- | 配列の i 番目と j 番目を入れ替える (範囲外なら変えない。シャッフルと並べ替えに使う)
swapAt :: forall a. Int -> Int -> Array a -> Array a
swapAt i j arr = case A.index arr i, A.index arr j of
  Just a, Just b -> fromMaybe arr (A.updateAt i b arr >>= A.updateAt j a)
  _, _ -> arr

-- | その曲を読み込む (再生するなら読み込み後に再生)
goTo :: Picker -> Boolean -> String -> Effect Unit
goTo pk playAfter value = do
  Ref.write playAfter pk.pending
  D.setValue pk.sel value
  D.dispatch pk.sel "change"
  v <- D.getValue pk.sel
  -- 編集中の曲を破棄しないことにした場合などは、選ばれていない
  when (v /= value) (Ref.write false pk.pending)

-- | 曲を読み込んだあとに呼ぶ: 再生する予定だったら true (予定は消える)
takePending :: Picker -> Effect Boolean
takePending pk = do
  p <- Ref.read pk.pending
  Ref.write false pk.pending
  pure p

-- | 順に再生する曲リスト。保存した曲リストが削除されていれば、いまの曲リスト (名前は空) に戻す
activeList :: Picker -> Effect Saved
activeList pk = do
  name <- Ref.read pk.active
  sv <- Ref.read pk.saved
  ks <- Ref.read pk.keys
  pure (fromMaybe { name: "", keys: ks } (A.find (\s -> s.name == name) sv))

-- | 曲リスト (name。空はいまの曲リスト) の曲を再生し、続きもそのリストの順に進むようにする。
-- | 編集中の曲を破棄しないことにしたときは、何も変えない
playFrom :: Picker -> String -> String -> Effect Unit
playFrom pk name value = do
  before <- Ref.read pk.active
  Ref.write name pk.active
  goTo pk true value
  v <- D.getValue pk.sel
  when (v /= value) (Ref.write before pk.active)
  renderLists pk

-- | 曲リストの前後の曲へ進む。自動 (曲の終わり) のときは「リスト再生」が入っているときだけ、
-- | 最後まで来たら「ループ」が入っていれば先頭に戻り、なければ止まる
advance :: Picker -> Boolean -> Boolean -> Int -> Effect Unit
advance pk auto playAfter delta = do
  es <- Ref.read pk.entries
  ks <- _.keys <$> activeList pk
  li <- D.getChecked =<< D.qs "#chkList"
  lp <- D.getChecked =<< D.qs "#chkLoop"
  cur <- D.getValue pk.sel
  let
    items = A.mapMaybe (\k -> A.find (\e -> keyOf e == k) es) ks
    n = A.length items
    raw = case A.findIndex (\e -> e.value == cur) items of
      Just i -> i + delta
      Nothing -> if delta >= 0 then 0 else n - 1
    idx
      | raw >= n = if auto && not lp then (-1) else 0
      | raw < 0 = n - 1
      | otherwise = raw
  when (n > 0 && (not auto || li) && idx >= 0) $
    for_ (A.index items idx) \e -> goTo pk playAfter e.value

-- ---------------------------------------------------------------- 再生パネルの曲リスト一覧

-- | 曲リスト一覧を描き直す: いまの曲リストと、名前を付けて保存した曲リスト。開いている一覧とスクロール位置は保つ。
-- | 曲や曲リストが変わったとき、曲を読み込んだときに呼ぶ
renderLists :: Picker -> Effect Unit
renderLists pk = do
  host <- D.qs "#playLists"
  scrolls <- D.qsa "#playLists .plsongs" >>= traverse \el -> Tuple <$> D.getData el "list" <*> D.scrollTop el
  es <- Ref.read pk.entries
  ks <- Ref.read pk.keys
  sv <- Ref.read pk.saved
  act <- _.name <$> activeList pk
  cur <- D.getValue pk.sel
  let
    byKey = Map.fromFoldable (map (\e -> Tuple (keyOf e) e) es)
    count xs = show (A.length xs)
    block name title keys = do
      box <- listBlock pk { byKey, act, cur } name title keys
      D.appendChild host box
  D.setHTML host ""
  if A.null ks && A.null sv then emptyNote host Txt.songPicker.listsEmpty
  else do
    block "" (Txt.songPicker.currentList { count: count ks }) ks
    for_ sv \s -> block s.name (Txt.songPicker.savedListOption { name: s.name, count: count s.keys }) s.keys
  D.qsa "#playLists .plsongs" >>= \els -> for_ els \el -> do
    name <- D.getData el "list"
    for_ (lookup name scrolls) (D.setScrollTop el)

-- | 曲リスト 1 つ分: 見出し (押すと曲の一覧を開閉)、再生ボタン、曲の一覧。
-- | 曲の一覧は開いたときに作る (曲の多いリストでも、閉じていれば軽い)
listBlock :: Picker -> { byKey :: Map.Map String Entry, act :: String, cur :: String } -> String -> String -> Array String -> Effect D.Element
listBlock pk { byKey, act, cur } name title keys = do
  box <- element "div" "plist"
  D.setClass box "on" (name == act)
  head <- element "div" "plhead"
  toggle <- element "button" "pltoggle"
  D.setText toggle title
  D.setTitle toggle Txt.songPicker.listToggleTip
  songs <- element "div" "plsongs"
  D.setData songs "list" name
  let
    show' opened = do
      D.setAttr toggle "aria-expanded" (if opened then "true" else "false")
      D.setHidden songs (not opened)
      D.setHTML songs ""
      when opened (forWithIndex_ keys song)
    song i k = do
      b <- element "button" "plsong"
      case Map.lookup k byKey of
        Just e -> do
          D.setText b (show (i + 1) <> ". " <> e.name)
          D.setClass b "cur" (e.value == cur)
          D.on b "click" \_ -> playFrom pk name e.value
        Nothing -> do
          D.setText b (show (i + 1) <> ". " <> unavailable k)
          D.setDisabled b true
      D.appendChild songs b
  opened0 <- A.elem name <$> Ref.read pk.openLists
  show' opened0
  D.on toggle "click" \_ -> do
    opened <- not <<< A.elem name <$> Ref.read pk.openLists
    Ref.modify_ (\xs -> if opened then A.snoc xs name else A.filter (_ /= name) xs) pk.openLists
    void <<< D.lsSet openStoreKey <<< jsonStringify =<< Ref.read pk.openLists
    show' opened
  D.appendChild head toggle
  when (name == act) do
    mark <- element "span" "pltarget"
    D.setText mark Txt.songPicker.listTarget
    D.setTitle mark Txt.songPicker.listTargetTip
    D.appendChild head mark
  let first = A.head (A.mapMaybe (\k -> Map.lookup k byKey) keys)
  playAll <- miniButton Txt.songPicker.listPlay Txt.songPicker.listPlayTip $ for_ first \e -> do
    chk <- D.qs "#chkList"
    D.setChecked chk true
    playFrom pk name e.value
  D.setDisabled playAll (first == Nothing)
  D.appendChild head playAll
  D.appendChild box head
  D.appendChild box songs
  pure box

-- | このアプリに無い曲の表示 (曲の識別子から曲名を取り出す)
unavailable :: String -> String
unavailable k = Txt.songPicker.unavailableSong { name: fromMaybe k (A.last (S.split (Pattern "\t") k)) }

-- ---------------------------------------------------------------- 曲の選択ダイアログ

-- | 作曲者のタブを並べる (並びは UiText.json の composerOrder。ここにない作曲者は最後に出てきた順)
orderComposers :: Array String -> Array String
orderComposers cs =
  A.filter (\c -> A.elem c cs) Txt.songPicker.composerOrder <> A.filter (\c -> not (A.elem c Txt.songPicker.composerOrder)) cs

-- | 下段のタブに出すグループ名 (作曲者名と重なる部分は省く)
subLabel :: String -> String -> String
subLabel composer g
  | Just _ <- S.stripPrefix (Pattern Txt.songPicker.masterpieceGroupPrefix) g = Txt.songPicker.masterpieceTab
  | Just _ <- S.stripPrefix (Pattern Txt.songPicker.folkGroupPrefix) g = Txt.songPicker.folkTab
  | g == composer = Txt.songPicker.allWorksTab
  | otherwise = case S.stripPrefix (Pattern (composer <> " ")) g of
      Just r -> r
      Nothing -> g

-- | 曲を一覧に足す (作曲者・グループ・曲名・読み・値)
addEntry :: Picker -> String -> String -> String -> String -> String -> Effect Unit
addEntry pk composer group name reading value = Ref.modify_ (_ `A.snoc` { composer, group, name, value, reading }) pk.entries

-- | 半角の英数字・記号 (文字コードが halfWidthEnd より前) の幅 (em)。それ以外 (全角) は 1
halfWidthEm :: Number
halfWidthEm = 0.58

halfWidthEnd :: Int
halfWidthEnd = 0x250

-- | 文字列のおおよその幅 (em)
emWidth :: String -> Number
emWidth s = A.foldl (\w c -> w + (if fromEnum c < halfWidthEnd then halfWidthEm else 1.0)) 0.0 (SCU.toCharArray s)

-- | 曲の一覧の列の幅 (em): 最小・最大と、曲名のほかに要る ＋ ボタンと余白
minColEm :: Number
minColEm = 11.0

maxColEm :: Number
maxColEm = 38.0

colPadEm :: Number
colPadEm = 4.4

-- | カタカナ (ァ〜ヶ) の文字コードの範囲と、対応するひらがなとの差
kataFirst :: Int
kataFirst = 0x30A1

kataLast :: Int
kataLast = 0x30F6

kanaOffset :: Int
kanaOffset = 0x60

-- | カタカナをひらがなにして小文字にそろえる (読みでの絞り込み用)
normalize :: String -> String
normalize = S.toLower >>> SCU.toCharArray >>> map kana >>> SCU.fromCharArray
  where
  kana c =
    let n = fromEnum c
    in if n >= kataFirst && n <= kataLast then fromMaybe c (toEnum (n - kanaOffset)) else c

-- | 曲の選択ダイアログの状態と要素。描画やボタンの関数はこれを受け取る (newPicker で 1 度だけ作る)
type Dialog =
  { picker :: Picker
  , selSaved :: Ref.Ref String -- 選んでいる保存済みの曲リストの名前
  , composer :: Ref.Ref String -- 上段のタブ (作曲者名か listTab)
  , group :: Ref.Ref String -- 下段のタブ (グループ名)
  , filter :: Ref.Ref String -- 絞り込みの文字 (空でなければ全曲から探す)
  , isOpen :: Ref.Ref Boolean -- 開いているか (Esc キーで閉じるために使う)
  , dlg :: D.Element -- ダイアログ全体 (背景をクリックすると閉じる)
  , cats :: D.Element -- 上段のタブを入れる場所
  , tabs :: D.Element -- 下段のタブを入れる場所
  , list :: D.Element -- 曲の一覧を入れる場所
  , filterBox :: D.Element -- 絞り込みの入力欄
  }

-- | 描き直すときに読んだ値 (行やボタンの処理は、描いた時点の値を使う)。
-- | es 全曲、ks 曲リスト、cur 選んでいる曲の値、q 絞り込みの文字 (normalize 済み)
type View = { es :: Array Entry, ks :: Array String, cur :: String, q :: String }

-- | 曲の選択を作る。曲の一覧・曲リスト・名前付きの曲リストを読み込み、選択欄 (sel) と連動させる。
-- | 返すのは App が使う Picker だけで、ダイアログの状態 (Dialog) はこのモジュールの中に閉じる
newPicker :: D.Element -> Effect Picker
newPicker sel = do
  entries <- Ref.new ([] :: Array Entry)
  keys <- loadStrings storeKey >>= Ref.new
  saved <- loadSaved >>= Ref.new
  active <- Ref.new ""
  openLists <- loadStrings openStoreKey >>= Ref.new
  pending <- Ref.new false
  let picker = { entries, keys, saved, active, openLists, pending, sel }
  selSaved <- Ref.new ""
  composer <- Ref.new ""
  group <- Ref.new ""
  filter <- Ref.new ""
  isOpen <- Ref.new false
  dlg <- D.qs "#songDlg"
  cats <- D.qs "#songCats"
  tabs <- D.qs "#songTabs"
  list <- D.qs "#songList"
  filterBox <- D.qs "#songFilter"
  let ui = { picker, selSaved, composer, group, filter, isOpen, dlg, cats, tabs, list, filterBox }
  -- ダイアログの操作: 開く・閉じる (×・背景・Esc)・絞り込み
  setupReadingToggle dlg
  D.on' "#btnPickSong" "click" (open ui)
  D.on' "#songDlgClose" "click" (close ui)
  D.on dlg "click" \e -> when (D.isSameEl (D.evTarget e) dlg) (close ui)
  D.on filterBox "input" \_ -> do
    v <- D.getValue filterBox
    Ref.write v filter
    render ui
  D.on sel "edited" \_ -> renderLists picker
  D.onWindow "keydown" \e -> do
    o <- Ref.read isOpen
    when (o && D.evKey e == "Escape") (close ui)
  pure picker

-- | 読みの表示の入切を保存する localStorage のキー
yomiKey :: String
yomiKey = "fmShowYomi"

-- | 読み (ひらがな) の表示の切り替え (ブラウザに保存。最初は表示)。隠すときはクラス noyomi を付ける (CSS)
setupReadingToggle :: D.Element -> Effect Unit
setupReadingToggle dlg = do
  yomi <- D.qs "#songYomi"
  saved <- D.lsGet yomiKey
  let showYomi = toMaybe saved /= Just "0"
  D.setChecked yomi showYomi
  D.setClass dlg "noyomi" (not showYomi)
  D.on yomi "change" \_ -> do
    on <- D.getChecked yomi
    D.setClass dlg "noyomi" (not on)
    void (D.lsSet yomiKey (if on then "1" else "0"))

-- | 開く: 絞り込みを空にして、選んでいる曲のタブを出す。選んでいる曲が一覧に無ければ (編集中の曲など)、
-- | 前に見ていたタブ (初めてなら先頭の作曲者)
open :: Dialog -> Effect Unit
open ui = do
  es <- Ref.read ui.picker.entries
  cur <- D.getValue ui.picker.sel
  ac <- Ref.read ui.composer
  case A.find (\e -> e.value == cur) es of
    Just e -> do
      Ref.write e.composer ui.composer
      Ref.write e.group ui.group
    Nothing -> when (ac == "") $ for_ (A.head (orderComposers (A.nub (map _.composer es)))) \c -> do
      Ref.write c ui.composer
      for_ (A.find (\e -> e.composer == c) es) \e -> Ref.write e.group ui.group
  Ref.write "" ui.filter
  D.setValue ui.filterBox ""
  render ui
  Ref.write true ui.isOpen
  D.setHidden ui.dlg false
  D.focus ui.filterBox

-- | ダイアログを閉じる
close :: Dialog -> Effect Unit
close ui = do
  Ref.write false ui.isOpen
  D.setHidden ui.dlg true

-- | 曲リストを f で変え、保存して描き直す。曲リストを変える操作はすべてここを通る
changeKeys :: Dialog -> (Array String -> Array String) -> Effect Unit
changeKeys ui f = do
  Ref.modify_ f ui.picker.keys
  saveKeys =<< Ref.read ui.picker.keys
  renderLists ui.picker
  renderKeep ui

-- | スクロール位置を保ったまま描き直す (曲リストの変更のとき)
renderKeep :: Dialog -> Effect Unit
renderKeep ui = do
  st <- D.scrollTop ui.list
  render ui
  D.setScrollTop ui.list st

-- | 描き直す: タブと、曲リストのタブなら曲リスト、それ以外は曲の一覧 (絞り込み中は全曲の検索結果)。
-- | 中身を一度空にしてから作り直す。曲リストはクラス pl を付けて 1 列にする
render :: Dialog -> Effect Unit
render ui = do
  es <- Ref.read ui.picker.entries
  cur <- D.getValue ui.picker.sel
  ac <- Ref.read ui.composer
  ag <- Ref.read ui.group
  ks <- Ref.read ui.picker.keys
  q <- normalize <$> Ref.read ui.filter
  D.setHTML ui.cats ""
  D.setHTML ui.tabs ""
  D.setHTML ui.list ""
  let playlist = q == "" && ac == listTab
  D.setClass ui.list "pl" playlist
  D.setStyle ui.list "grid-template-columns" ""
  renderTabs ui es { ac, ag, q, listLength: A.length ks }
  let view = { es, ks, cur, q }
  if playlist then renderPlaylist ui view
  else renderSongs ui view (if q == "" then A.filter (\e -> e.composer == ac && e.group == ag) es else search q es)

-- | 上段 (★ 曲リストと作曲者。曲数を添える) と下段 (選んだ作曲者のグループ) のタブ。
-- | 下段はグループが 2 つ以上あるときだけ出す。絞り込み中は、どのタブも選んでいない表示にする
renderTabs :: Dialog -> Array Entry -> { ac :: String, ag :: String, q :: String, listLength :: Int } -> Effect Unit
renderTabs ui es { ac, ag, q, listLength } = do
  let
    count f = A.length (A.filter f es)
    groupsOf c = A.nub (map _.group (A.filter (\e -> e.composer == c) es))
    sub = if ac == listTab then [] else groupsOf ac
    -- 上段のタブ。押すと絞り込みを空にする
    catButton label on act = do
      b <- D.createElement "button"
      D.setText b label
      D.setClass b "cat" true
      D.setClass b "on" on
      D.on b "click" \_ -> do
        act
        Ref.write "" ui.filter
        D.setValue ui.filterBox ""
        render ui
      D.appendChild ui.cats b
  catButton (listTab <> " (" <> show listLength <> ")") (q == "" && ac == listTab) do
    Ref.write listTab ui.composer
    Ref.write "" ui.group
  for_ (orderComposers (A.nub (map _.composer es))) \c ->
    catButton (c <> " (" <> show (count (\e -> e.composer == c)) <> ")") (q == "" && c == ac) do
      Ref.write c ui.composer
      for_ (A.head (groupsOf c)) \g -> Ref.write g ui.group
  when (q == "" && A.length sub > 1) $ for_ sub \g -> do
    b <- D.createElement "button"
    D.setText b (subLabel ac g <> " (" <> show (count (\e -> e.composer == ac && e.group == g)) <> ")")
    D.setClass b "tab" true
    D.setClass b "on" (g == ag)
    D.on b "click" \_ -> do
      Ref.write g ui.group
      render ui
    D.appendChild ui.tabs b
  D.setHidden ui.tabs (q /= "" || A.length sub <= 1)

-- | 絞り込み: 空白で区切った語がすべて、曲名・作曲者・グループ・読みのどこかに含まれる曲
search :: String -> Array Entry -> Array Entry
search q = A.filter hit
  where
  words = A.filter (_ /= "") (S.split (Pattern " ") (S.replaceAll (Pattern "\x3000") (Replacement " ") q))
  hit e =
    let hay = normalize e.name <> " " <> normalize e.composer <> " " <> normalize e.group <> " " <> e.reading
    in A.all (\w -> S.contains (Pattern w) hay) words

-- ---------------------------------------------------------------- 曲の一覧

-- | 曲の一覧 (タブの曲か検索結果)。先頭に「全て曲リストに追加」、続けて 1 曲ずつの行
renderSongs :: Dialog -> View -> Array Entry -> Effect Unit
renderSongs ui { ks, cur, q } shown = do
  -- いま見えている曲 (タブの曲、または検索結果) を、まだ入っていないものだけ一括で曲リストに加える
  let fresh = A.filter (\e -> not (A.elem (keyOf e) ks)) shown
  unless (A.null shown) do
    tools <- element "div" "pltools"
    addAll <- miniButton
      (if A.null fresh then Txt.songPicker.allInPlaylist else Txt.songPicker.addAll { target: if q == "" then Txt.songPicker.addAllTargetTab else Txt.songPicker.addAllTargetSearch, count: show (A.length fresh) })
      Txt.songPicker.addAllTip
      (changeKeys ui (\arr -> arr <> map keyOf fresh))
    D.setDisabled addAll (A.null fresh)
    D.appendChild tools addAll
    D.appendChild ui.list tools
  let
    labelOf e = if q == "" then e.name else e.composer <> " / " <> e.name
    -- 曲名の一番長いものが折り返さない幅にそろえる
    colEm = min maxColEm (max minColEm (A.foldl (\m e -> max m (emWidth (labelOf e))) 0.0 shown + colPadEm))
  D.setStyle ui.list "grid-template-columns" ("repeat(auto-fill, minmax(min(100%, " <> show colEm <> "em), 1fr))")
  for_ shown \e -> songRow ui ks cur e (labelOf e)
  when (A.null shown) $ emptyNote ui.list Txt.songPicker.noMatch

-- | 曲の一覧の 1 行: 曲名 (押すと読み込んで閉じる。再生はしない) と ＋ / ✓ (曲リストに加える / 外す)
songRow :: Dialog -> Array String -> String -> Entry -> String -> Effect Unit
songRow ui ks cur e label = do
  row <- element "div" "songrow"
  b <- element "button" "song"
  D.setClass b "cur" (e.value == cur)
  songLabel b e label
  D.on b "click" \_ -> do
    D.setValue ui.picker.sel e.value
    D.dispatch ui.picker.sel "change"
    close ui
  D.appendChild row b
  let inList = A.elem (keyOf e) ks
  ab <- miniButton (if inList then "✓" else "＋") (if inList then Txt.songPicker.removeFromPlaylist else Txt.songPicker.addToPlaylist)
    (changeKeys ui (\arr -> if inList then A.filter (_ /= keyOf e) arr else A.snoc arr (keyOf e)))
  D.setClass ab "in" inList
  D.appendChild row ab
  D.appendChild ui.list row

-- ---------------------------------------------------------------- 曲リスト (「★ 曲リスト」タブ)

-- | 「★ 曲リスト」タブ: 保存・書き出しの操作、シャッフル・空にする、曲の並び (空なら使い方の説明)
renderPlaylist :: Dialog -> View -> Effect Unit
renderPlaylist ui view@{ ks } = do
  playlistTools ui view
  if A.null ks then emptyNote ui.list Txt.songPicker.playlistEmpty
  else do
    tools <- element "div" "pltools"
    shuf <- miniButton Txt.songPicker.shuffle Txt.songPicker.shuffleTip do
      ks' <- Ref.read ui.picker.keys
      sh <- shuffle ks'
      changeKeys ui (const sh)
    clr <- miniButton Txt.songPicker.clear Txt.songPicker.clearTip do
      ok <- D.confirm Txt.songPicker.clearConfirm
      when ok (changeKeys ui (const []))
    D.setDisabled shuf (A.length ks < 2)
    D.appendChild tools shuf
    D.appendChild tools clr
    D.appendChild ui.list tools
    forWithIndex_ ks (playlistRow ui view)

-- | 名前を付けて保存した曲リストの読み込み・削除・保存と、JSON の書き出し・読み込み
playlistTools :: Dialog -> View -> Effect Unit
playlistTools ui { es, ks } = do
  sv <- Ref.read ui.picker.saved
  selN0 <- Ref.read ui.selSaved
  -- 選んでいた保存済みの曲リストが削除されていたら、選んでいない状態にする
  let
    selN = if A.any (\s -> s.name == selN0) sv then selN0 else ""
    chosen = A.find (\s -> s.name == selN) sv
  bar <- element "div" "pltools"
  pick <- D.createElement "select"
  D.setTitle pick Txt.songPicker.savedListsTip
  D.addOption pick Txt.songPicker.savedListsNone ""
  for_ sv \s -> D.addOption pick (Txt.songPicker.savedListOption { name: s.name, count: show (A.length s.keys) }) s.name
  D.setValue pick selN
  D.on pick "change" \_ -> do
    v <- D.getValue pick
    Ref.write v ui.selSaved
    renderKeep ui
  load <- miniButton Txt.songPicker.load Txt.songPicker.loadTip do
    for_ chosen \s -> do
      ok <- if A.null ks || ks == s.keys then pure true
            else D.confirm (Txt.songPicker.loadConfirm { name: s.name })
      when ok do
        Ref.write "" ui.picker.active -- 読み込んだ曲リストを、順に再生する対象にする
        changeKeys ui (const s.keys)
  D.setDisabled load (selN == "")
  loadAdd <- miniButton Txt.songPicker.loadAppend Txt.songPicker.loadAppendTip do
    for_ chosen \s ->
      changeKeys ui (\arr -> arr <> A.filter (\k -> not (A.elem k arr)) s.keys)
  D.setDisabled loadAdd (selN == "")
  delete <- miniButton Txt.songPicker.delete Txt.songPicker.deleteTip do
    ok <- D.confirm (Txt.songPicker.deleteConfirm { name: selN })
    when ok do
      storeLists ui (A.filter (\s -> s.name /= selN) sv) ""
  D.setDisabled delete (selN == "")
  save <- miniButton Txt.songPicker.save Txt.songPicker.saveTip (saveAs ui sv selN)
  D.setDisabled save (A.null ks)
  export <- miniButton Txt.songPicker.exportJson Txt.songPicker.exportJsonTip do
    cur <- Ref.read ui.picker.keys
    let
      -- 保存した曲リストから変えていなければ、その名前をファイル名にする
      name = maybe "" _.name (A.find (\s -> s.name == selN && s.keys == cur) sv)
      file = (if name == "" then Txt.songPicker.exportFileName else fileSafe name) <> ".json"
    D.downloadText file (playlistJson name es cur) "application/json"
  D.setDisabled export (A.null ks)
  imp <- importButton ui Txt.songPicker.importJson Txt.songPicker.importJsonTip false
  impAdd <- importButton ui Txt.songPicker.importAppendJson Txt.songPicker.importAppendJsonTip true
  for_ [ pick, load, loadAdd, delete, save, export, imp, impAdd ] (D.appendChild bar)
  D.appendChild ui.list bar

-- | 名前付きの曲リストを保存し直し、selected を選んで描き直す
storeLists :: Dialog -> Array Saved -> String -> Effect Unit
storeLists ui lists selected = do
  Ref.write lists ui.picker.saved
  storeSaved lists
  renderLists ui.picker
  Ref.write selected ui.selSaved
  renderKeep ui

-- | 名前を聞いて、いまの曲リストを保存する (同じ名前があれば確認して上書き)
saveAs :: Dialog -> Array Saved -> String -> Effect Unit
saveAs ui sv selN = do
  r <- toMaybe <$> D.prompt Txt.songPicker.savePrompt selN
  for_ r \raw -> do
    let name = S.trim raw
    when (name /= "") do
      cur <- Ref.read ui.picker.keys
      ok <- if A.any (\s -> s.name == name) sv then D.confirm (Txt.songPicker.overwriteConfirm { name }) else pure true
      when ok $ storeLists ui (A.filter (\s -> s.name /= name) sv `A.snoc` { name, keys: cur }) name

-- | JSON を読み込むボタン (append なら追加、そうでなければ置き換え)。
-- | label の中に隠した file 入力を置くので、label を押すとファイル選択が開く。
-- | 同じファイルをもう一度読み込めるように、値は毎回空にする
importButton :: Dialog -> String -> String -> Boolean -> Effect D.Element
importButton ui label title append = do
  button <- D.createElement "label"
  D.setClass button "filebtn" true
  D.setClass button "mini" true
  D.setTitle button title
  D.setText button label
  input <- D.createElement "input"
  D.setAttr input "type" "file"
  D.setAttr input "accept" ".json,application/json"
  D.setHidden input true
  D.appendChild button input
  D.on input "change" \e -> do
    let files = D.evFiles e
    D.setValue input ""
    for_ (A.head files) \f -> D.readFileBytes f \bytes ->
      case parsePlaylist (D.decodeUtf8 bytes) of
        Nothing -> D.alert Txt.songPicker.importInvalid
        Just songs -> importSongs ui append songs
  pure button

-- | 読み込んだ曲を曲リストに入れる (append なら、入っていない曲を後ろに足す)。
-- | このアプリに無い曲もそのまま入れて (一覧では「読み込めません」と出る)、その数を知らせる
importSongs :: Dialog -> Boolean -> Array { group :: String, name :: String } -> Effect Unit
importSongs ui append songs = do
  es <- Ref.read ui.picker.entries
  cur <- Ref.read ui.picker.keys
  let
    resolve x = case A.find (\en -> en.group == x.group && en.name == x.name) es of
      Just en -> keyOf en
      -- グループ名が変わっていても、同じ曲名の曲が 1 つだけならそれを使う
      Nothing -> case A.filter (\en -> en.name == x.name) es of
        [ en ] -> keyOf en
        _ -> x.group <> "\t" <> x.name
    fileKeys = A.nub (map resolve songs)
    -- 追加のときは、すでに入っている曲を除いて後ろに足す
    added = A.filter (\k -> not (A.elem k cur)) fileKeys
    newKeys = if append then cur <> added else fileKeys
    missing = A.length (A.filter (\k -> not (A.any (\en -> keyOf en == k) es)) (if append then added else fileKeys))
  ok <- if append || A.null cur || cur == newKeys then pure true
        else D.confirm (Txt.songPicker.importConfirm { count: show (A.length newKeys) })
  when ok do
    unless append (Ref.write "" ui.picker.active)
    changeKeys ui (const newKeys)
    when (missing > 0) $ D.alert (Txt.songPicker.importMissing { count: show missing })

-- | 曲リストの 1 行: 番号、並べ替えのつまみ、曲名、▲▼✕
playlistRow :: Dialog -> View -> Int -> String -> Effect Unit
playlistRow ui { es, ks, cur } i k = do
  row <- element "div" "songrow"
  D.setClass row "plrow" true
  num <- element "span" "num"
  D.setText num (show (i + 1))
  D.appendChild row num
  grip <- dragGrip ui row i
  D.appendChild row grip
  b <- element "button" "song"
  case A.find (\e -> keyOf e == k) es of
    Just e -> do
      D.setClass b "cur" (e.value == cur)
      songLabel b e e.name
      D.on b "click" \_ -> do
        playFrom ui.picker "" e.value
        close ui
    Nothing -> do
      D.setText b (unavailable k)
      D.setDisabled b true
  D.appendChild row b
  up <- miniButton "▲" Txt.songPicker.moveUp (changeKeys ui (swapAt i (i - 1)))
  D.setDisabled up (i == 0)
  down <- miniButton "▼" Txt.songPicker.moveDown (changeKeys ui (swapAt i (i + 1)))
  D.setDisabled down (i == A.length ks - 1)
  rm <- miniButton "✕" Txt.songPicker.removeFromPlaylist (changeKeys ui (\arr -> fromMaybe arr (A.deleteAt i arr)))
  for_ [ up, down, rm ] (D.appendChild row)
  D.appendChild ui.list row

-- | つかんで上下にドラッグすると行を並べ替えるつまみ (マウス・タッチ両方)
dragGrip :: Dialog -> D.Element -> Int -> Effect D.Element
dragGrip ui row i = do
  grip <- element "span" "grip"
  D.setText grip "⠿"
  D.setTitle grip Txt.songPicker.dragTip
  dragTo <- Ref.new i
  let
    clearMarks = do
      rows <- D.qsa "#songList .plrow"
      for_ rows \r -> do
        D.setClass r "over" false
        D.setClass r "drag" false
  -- 押している間はポインタをつかんだままにして (指が行の外へ出ても届く)、指の下の行を移動先にする
  D.on grip "pointerdown" \e -> do
    D.preventDefault e
    D.setPointerCapture grip (D.evPointerId e)
    Ref.write i dragTo
    D.setClass row "drag" true
  D.on grip "pointermove" \e -> do
    held <- D.hasPointerCapture grip (D.evPointerId e)
    when held do
      rows <- D.qsa "#songList .plrow"
      rs <- traverse D.rect rows
      let
        y = D.evY e
        idx = fromMaybe (A.length rs - 1) (A.findIndex (\r -> y < r.top + r.height) rs)
      Ref.write idx dragTo
      forWithIndex_ rows \j r -> D.setClass r "over" (j == idx && j /= i)
  D.on grip "pointerup" \e -> do
    held <- D.hasPointerCapture grip (D.evPointerId e)
    when held do
      D.releasePointerCapture grip (D.evPointerId e)
      t <- Ref.read dragTo
      clearMarks
      when (t /= i) (changeKeys ui (moveItem i t))
  D.on grip "pointercancel" \_ -> clearMarks
  pure grip

-- ---------------------------------------------------------------- 要素を作る小さな関数

-- | クラス名を付けた要素
element :: String -> String -> Effect D.Element
element tag cls = do
  el <- D.createElement tag
  D.setClass el cls true
  pure el

-- | 小さなボタン (title は説明)
miniButton :: String -> String -> Effect Unit -> Effect D.Element
miniButton text title act = do
  b <- element "button" "mini"
  D.setText b text
  D.setTitle b title
  D.on b "click" \_ -> act
  pure b

-- | 曲名のボタンの中身 (曲名と読み)
songLabel :: D.Element -> Entry -> String -> Effect Unit
songLabel b e label = do
  D.setText b label
  when (e.reading /= "") do
    y <- D.createElement "span"
    D.setText y e.reading
    D.setClass y "yomi" true
    D.appendChild b y

-- | 何も無いときの説明
emptyNote :: D.Element -> String -> Effect Unit
emptyNote parent text = do
  p <- D.createElement "p"
  D.setText p text
  D.setClass p "empty" true
  D.appendChild parent p
