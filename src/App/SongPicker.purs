-- | タブ付きの曲選択画面。#songSelect (選択の本体) はそのままで、
-- | 「曲を選ぶ…」ボタンから開く一覧画面で選ぶと select の値を変えて change を送る。
-- | 上段のタブは作曲者、下段のタブはその作曲者のグループ (全曲版・名曲の主題など)。
-- | 先頭の「曲リスト」タブはプレイリスト (曲を足す・並べ替える・順に連続再生する)。
module App.SongPicker (Entry, LibSong, Picker, parseLibrary, newPicker, addEntry, advance, takePending) where

import Prelude

import Data.Array as A
import Data.Argonaut.Core as J
import Data.Argonaut.Parser (jsonParser)
import Foreign.Object as O
import Data.Either (hush)
import Data.Enum (fromEnum, toEnum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Nullable (toMaybe)
import Data.Traversable (traverse)
import Util (jsonStringify, jsonStringifyPretty)
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Effect (Effect)
import Effect.Ref as Ref
import Web.Dom as D

type Entry = { composer :: String, group :: String, name :: String, value :: String, reading :: String }

type Picker =
  { entries :: Ref.Ref (Array Entry)
  , keys :: Ref.Ref (Array String) -- 曲リスト (曲の識別子の並び)
  , pending :: Ref.Ref Boolean -- 曲を読み込んだら再生する
  , sel :: D.Element
  }

-- | songs/index.json: 外のファイルにある曲の一覧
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
    pure { group, name, file, reading: fromMaybe "" (str "reading"), composer: fromMaybe "その他" (str "composer") }

-- | 曲の選択ダイアログの、自分で作る曲リストのタブ名
listTab :: String
listTab = "★ 曲リスト"

-- | 曲を特定するキー (グループ名とタブ区切りの曲名。曲リストの保存に使う)
keyOf :: Entry -> String
keyOf e = e.group <> "\t" <> e.name

-- | 作業中の曲リストの localStorage のキー
storeKey :: String
storeKey = "fmPlaylist"

-- | 作業中の曲リストを読む (壊れていれば空)
loadKeys :: Effect (Array String)
loadKeys = do
  v <- D.lsGet storeKey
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

-- | 曲リストの前後の曲へ進む。自動 (曲の終わり) のときは「リスト再生」が入っているときだけ、
-- | 最後まで来たら「ループ」が入っていれば先頭に戻り、なければ止まる
advance :: Picker -> Boolean -> Boolean -> Int -> Effect Unit
advance pk auto playAfter delta = do
  es <- Ref.read pk.entries
  ks <- Ref.read pk.keys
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

-- | 曲を一覧に足す (作曲者・グループ・曲名・読み・値)
addEntry :: Picker -> String -> String -> String -> String -> String -> Effect Unit
addEntry pk composer group name reading value = Ref.modify_ (_ `A.snoc` { composer, group, name, value, reading }) pk.entries

-- | 文字列のおおよその幅 (em)。全角は 1、半角の英数字・記号は 0.58
emWidth :: String -> Number
emWidth s = A.foldl (\w c -> w + (if fromEnum c < 0x250 then 0.58 else 1.0)) 0.0 (SCU.toCharArray s)

-- | カタカナをひらがなにして小文字にそろえる (読みでの絞り込み用)
normalize :: String -> String
normalize = S.toLower >>> SCU.toCharArray >>> map kana >>> SCU.fromCharArray
  where
  kana c =
    let n = fromEnum c
    in if n >= 0x30A1 && n <= 0x30F6 then fromMaybe c (toEnum (n - 0x60)) else c

-- | 曲の選択を作る。曲の一覧・曲リスト・名前付きの曲リストを読み込み、選択欄 (sel) と連動させる
newPicker :: D.Element -> Effect Picker
newPicker sel = do
  entries <- Ref.new ([] :: Array Entry)
  keys <- loadKeys >>= Ref.new
  pending <- Ref.new false
  savedR <- loadSaved >>= Ref.new
  selSaved <- Ref.new ""
  let pk = { entries, keys, pending, sel }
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

    -- スクロール位置を保ったまま描き直す (曲リストの変更のとき)
    renderKeep :: Unit -> Effect Unit
    renderKeep _ = do
      st <- D.scrollTop list
      render unit
      D.setScrollTop list st

    changeKeys :: (Array String -> Array String) -> Effect Unit
    changeKeys f = do
      Ref.modify_ f keys
      saveKeys =<< Ref.read keys
      renderKeep unit

    render :: Unit -> Effect Unit
    render _ = do
      es <- Ref.read entries
      cur <- D.getValue sel
      ac <- Ref.read activeC
      ag <- Ref.read activeG
      ks <- Ref.read keys
      q <- normalize <$> Ref.read filt
      D.setHTML cats ""
      D.setHTML tabs ""
      D.setHTML list ""
      D.setClass list "pl" (q == "" && ac == listTab)
      D.setStyle list "grid-template-columns" ""
      let
        count f = A.length (A.filter f es)
        groupsOf c = A.nub (map _.group (A.filter (\e -> e.composer == c) es))
        sub = if ac == listTab then [] else groupsOf ac
        tabBtn label on act = do
          b <- D.createElement "button"
          D.setText b label
          D.setClass b "cat" true
          D.setClass b "on" on
          D.on b "click" \_ -> do
            act
            Ref.write "" filt
            D.setValue fin ""
            render unit
          D.appendChild cats b
      tabBtn (listTab <> " (" <> show (A.length ks) <> ")") (q == "" && ac == listTab) do
        Ref.write listTab activeC
        Ref.write "" activeG
      for_ (orderComposers (A.nub (map _.composer es))) \c ->
        tabBtn (c <> " (" <> show (count (\e -> e.composer == c)) <> ")") (q == "" && c == ac) do
          Ref.write c activeC
          for_ (A.head (groupsOf c)) \g -> Ref.write g activeG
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
        mkLabel b e label = do
          D.setText b label
          when (e.reading /= "") do
            y <- D.createElement "span"
            D.setText y e.reading
            D.setClass y "yomi" true
            D.appendChild b y
        small txt title act = do
          b <- D.createElement "button"
          D.setClass b "mini" true
          D.setText b txt
          D.setTitle b title
          D.on b "click" \_ -> act
          pure b
        -- 通常の曲の行: 曲名 (読み込む) と ＋ (曲リストへ)
        songRow e label = do
          row <- D.createElement "div"
          D.setClass row "songrow" true
          b <- D.createElement "button"
          D.setClass b "song" true
          D.setClass b "cur" (e.value == cur)
          mkLabel b e label
          D.on b "click" \_ -> do
            D.setValue sel e.value
            D.dispatch sel "change"
            close
          D.appendChild row b
          let inList = A.elem (keyOf e) ks
          ab <- small (if inList then "✓" else "＋") (if inList then "曲リストから外す" else "曲リストに加える")
            (changeKeys (\arr -> if inList then A.filter (_ /= keyOf e) arr else A.snoc arr (keyOf e)))
          D.setClass ab "in" inList
          D.appendChild row ab
          D.appendChild list row
        words = A.filter (_ /= "") (S.split (Pattern " ") (S.replaceAll (Pattern "\x3000") (Replacement " ") q))
        hit e =
          let hay = normalize e.name <> " " <> normalize e.composer <> " " <> normalize e.group <> " " <> e.reading
          in A.all (\w -> S.contains (Pattern w) hay) words
        shown = if q == "" then A.filter (\e -> e.composer == ac && e.group == ag) es else A.filter hit es
      if q == "" && ac == listTab then do
        sv <- Ref.read savedR
        selN0 <- Ref.read selSaved
        let selN = if A.any (\s -> s.name == selN0) sv then selN0 else ""
        bar <- D.createElement "div"
        D.setClass bar "pltools" true
        pick <- D.createElement "select"
        D.setTitle pick "名前を付けて保存した曲リスト"
        D.addOption pick "(保存した曲リストを選ぶ)" ""
        for_ sv \s -> D.addOption pick (s.name <> " (" <> show (A.length s.keys) <> "曲)") s.name
        D.setValue pick selN
        D.on pick "change" \_ -> do
          v <- D.getValue pick
          Ref.write v selSaved
          renderKeep unit
        ld <- small "読み込む" "選んだ曲リストに置き換える" do
          for_ (A.find (\s -> s.name == selN) sv) \s -> do
            ok <- if A.null ks || ks == s.keys then pure true
                  else D.confirm ("いまの曲リストを「" <> s.name <> "」で置き換えます。よろしいですか?\n(いまの曲リストは、先に名前を付けて保存すると残せます)")
            when ok (changeKeys (const s.keys))
        D.setDisabled ld (selN == "")
        ldAdd <- small "追加で読み込む" "選んだ曲リストの曲を、いまの曲リストの後ろに加える (入っている曲は除く)" do
          for_ (A.find (\s -> s.name == selN) sv) \s ->
            changeKeys (\arr -> arr <> A.filter (\k -> not (A.elem k arr)) s.keys)
        D.setDisabled ldAdd (selN == "")
        dl <- small "削除" "選んだ保存済みの曲リストを削除する" do
          ok <- D.confirm ("保存した曲リスト「" <> selN <> "」を削除します。よろしいですか?")
          when ok do
            let sv' = A.filter (\s -> s.name /= selN) sv
            Ref.write sv' savedR
            storeSaved sv'
            Ref.write "" selSaved
            renderKeep unit
        D.setDisabled dl (selN == "")
        sv2 <- small "名前を付けて保存" "いまの曲リストに名前を付けて保存する (同じ名前なら上書き)" do
          r <- toMaybe <$> D.prompt "曲リストの名前を入れてください" selN
          for_ r \raw -> do
            let nm = S.trim raw
            when (nm /= "") do
              cur' <- Ref.read keys
              ok <- if A.any (\s -> s.name == nm) sv then D.confirm ("「" <> nm <> "」はすでにあります。上書きします。よろしいですか?") else pure true
              when ok do
                let sv' = A.filter (\s -> s.name /= nm) sv `A.snoc` { name: nm, keys: cur' }
                Ref.write sv' savedR
                storeSaved sv'
                Ref.write nm selSaved
                renderKeep unit
        D.setDisabled sv2 (A.null ks)
        ex <- small "JSON で書き出す" "いまの曲リストを JSON ファイルに書き出す" do
          cur' <- Ref.read keys
          let
            named = A.find (\s -> s.name == selN && s.keys == cur') sv
            nm = case named of
              Just s -> s.name
              Nothing -> ""
            file = (if nm == "" then "曲リスト" else fileSafe nm) <> ".json"
          D.downloadText file (playlistJson nm es cur') "application/json"
        D.setDisabled ex (A.null ks)
        let
          -- JSON を読み込む (置き換え / 追加)
          mkImport label title append = do
            imp <- D.createElement "label"
            D.setClass imp "filebtn" true
            D.setClass imp "mini" true
            D.setTitle imp title
            D.setText imp label
            inp <- D.createElement "input"
            D.setAttr inp "type" "file"
            D.setAttr inp "accept" ".json,application/json"
            D.setHidden inp true
            D.appendChild imp inp
            D.on inp "change" \e -> do
              let files = D.evFiles e
              D.setValue inp ""
              for_ (A.head files) \f -> D.readFileBytes f \bytes ->
                case parsePlaylist (D.decodeUtf8 bytes) of
                  Nothing -> D.alert "曲リストの JSON として読み込めませんでした。このアプリの「JSON で書き出す」で作ったファイルを選んでください。"
                  Just songs -> do
                    es' <- Ref.read entries
                    cur' <- Ref.read keys
                    let
                      resolve x = case A.find (\en -> en.group == x.group && en.name == x.name) es' of
                        Just en -> keyOf en
                        -- グループ名が変わっていても、同じ曲名の曲が 1 つだけならそれを使う
                        Nothing -> case A.filter (\en -> en.name == x.name) es' of
                          [ en ] -> keyOf en
                          _ -> x.group <> "\t" <> x.name
                      fileKeys = A.nub (map resolve songs)
                      -- 追加のときは、すでに入っている曲を除いて後ろに足す
                      added = A.filter (\k -> not (A.elem k cur')) fileKeys
                      newKeys = if append then cur' <> added else fileKeys
                      missing = A.length (A.filter (\k -> not (A.any (\en -> keyOf en == k) es')) (if append then added else fileKeys))
                    ok <- if append || A.null cur' || cur' == newKeys then pure true
                          else D.confirm ("いまの曲リストを、ファイルの " <> show (A.length newKeys) <> " 曲で置き換えます。よろしいですか?\n(いまの曲リストは、先に名前を付けて保存すると残せます)")
                    when ok do
                      changeKeys (const newKeys)
                      when (missing > 0) $ D.alert (show missing <> " 曲は、このアプリに見つからなかったため「読み込めません」と表示されます。")
            pure imp
        imp <- mkImport "JSON を読み込む" "書き出した JSON ファイルを読み込んで、曲リストを置き換える" false
        impAdd <- mkImport "JSON を追加で読み込む" "書き出した JSON ファイルの曲を、いまの曲リストの後ろに加える (入っている曲は除く)" true
        for_ [ pick, ld, ldAdd, dl, sv2, ex, imp, impAdd ] (D.appendChild bar)
        D.appendChild list bar
        if A.null ks then do
          p <- D.createElement "p"
          D.setText p "曲リストは空です。曲の右にある ＋ を押すと加わります。「リスト再生」を入れると、この順に続けて再生します。"
          D.setClass p "empty" true
          D.appendChild list p
        else do
          tools <- D.createElement "div"
          D.setClass tools "pltools" true
          shuf <- small "🔀 シャッフル" "曲リストの順番をランダムに入れ替える" do
            ks' <- Ref.read keys
            sh <- shuffle ks'
            changeKeys (const sh)
          clr <- small "リストを空にする" "曲リストの曲をすべて外す" do
            ok <- D.confirm "曲リストの曲をすべて外します。よろしいですか?"
            when ok (changeKeys (const []))
          D.setDisabled shuf (A.length ks < 2)
          D.appendChild tools shuf
          D.appendChild tools clr
          D.appendChild list tools
          forWithIndex_ ks \i k -> do
            row <- D.createElement "div"
            D.setClass row "songrow" true
            D.setClass row "plrow" true
            num <- D.createElement "span"
            D.setClass num "num" true
            D.setText num (show (i + 1))
            D.appendChild row num
            -- つかんでドラッグすると並べ替えられる (マウス・タッチ両方)
            grip <- D.createElement "span"
            D.setClass grip "grip" true
            D.setText grip "⠿"
            D.setTitle grip "つかんで上下にドラッグすると並べ替えられます"
            dragTo <- Ref.new i
            let
              clearMarks = do
                rows <- D.qsa "#songList .plrow"
                for_ rows \r -> do
                  D.setClass r "over" false
                  D.setClass r "drag" false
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
                when (t /= i) (changeKeys (moveItem i t))
            D.on grip "pointercancel" \_ -> clearMarks
            D.appendChild row grip
            b <- D.createElement "button"
            D.setClass b "song" true
            case A.find (\e -> keyOf e == k) es of
              Just e -> do
                D.setClass b "cur" (e.value == cur)
                mkLabel b e e.name
                D.on b "click" \_ -> do
                  goTo pk true e.value
                  close
              Nothing -> do
                D.setText b (fromMaybe k (A.last (S.split (Pattern "\t") k)) <> " (読み込めません)")
                D.setDisabled b true
            D.appendChild row b
            up <- small "▲" "上へ" (changeKeys (swapAt i (i - 1)))
            D.setDisabled up (i == 0)
            down <- small "▼" "下へ" (changeKeys (swapAt i (i + 1)))
            D.setDisabled down (i == A.length ks - 1)
            rm <- small "✕" "曲リストから外す" (changeKeys (\arr -> fromMaybe arr (A.deleteAt i arr)))
            for_ [ up, down, rm ] (D.appendChild row)
            D.appendChild list row
      else do
        -- いま見えている曲 (タブの曲、または検索結果) を、まだ入っていないものだけ一括で曲リストに加える
        let fresh = A.filter (\e -> not (A.elem (keyOf e) ks)) shown
        unless (A.null shown) do
          tools <- D.createElement "div"
          D.setClass tools "pltools" true
          addAll <- small
            (if A.null fresh then "✓ すべて曲リストに入っています" else "＋ " <> (if q == "" then "このタブの曲" else "検索結果") <> "を全て曲リストに追加 (" <> show (A.length fresh) <> ")")
            "まだ曲リストに入っていない曲を、表示順にすべて加えます"
            (changeKeys (\arr -> arr <> map keyOf fresh))
          D.setDisabled addAll (A.null fresh)
          D.appendChild tools addAll
          D.appendChild list tools
        let
          labelOf e = if q == "" then e.name else e.composer <> " / " <> e.name
          -- 曲名の一番長いものが折り返さない幅にそろえる (＋ ボタンと余白で 4.4em)
          colEm = min 38.0 (max 11.0 (A.foldl (\m e -> max m (emWidth (labelOf e))) 0.0 shown + 4.4))
        D.setStyle list "grid-template-columns" ("repeat(auto-fill, minmax(min(100%, " <> show colEm <> "em), 1fr))")
        for_ shown \e -> songRow e (labelOf e)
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
  -- 読みの表示 (ブラウザに保存)
  yomi <- D.qs "#songYomi"
  saved <- D.lsGet "fmShowYomi"
  let showYomi = toMaybe saved /= Just "0"
  D.setChecked yomi showYomi
  D.setClass dlg "noyomi" (not showYomi)
  D.on yomi "change" \_ -> do
    on <- D.getChecked yomi
    D.setClass dlg "noyomi" (not on)
    void (D.lsSet "fmShowYomi" (if on then "1" else "0"))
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
  pure pk
