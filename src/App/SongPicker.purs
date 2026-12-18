-- | タブ付きの曲選択画面。#songSelect (選択の本体) はそのままで、
-- | 「曲を選ぶ…」ボタンから開く一覧画面で選ぶと select の値を変えて change を送る。
module App.SongPicker (Entry, Picker, newPicker, addEntry) where

import Prelude

import Data.Array as A
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String as S
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Ref as Ref
import Web.Dom as D

type Entry = { group :: String, name :: String, value :: String }

type Picker = { entries :: Ref.Ref (Array Entry) }

addEntry :: Picker -> String -> String -> String -> Effect Unit
addEntry pk group name value = Ref.modify_ (_ `A.snoc` { group, name, value }) pk.entries

newPicker :: D.Element -> Effect Picker
newPicker sel = do
  entries <- Ref.new ([] :: Array Entry)
  active <- Ref.new ""
  filt <- Ref.new ""
  isOpen <- Ref.new false
  dlg <- D.qs "#songDlg"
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
      q <- S.toLower <$> Ref.read filt
      D.setHTML tabs ""
      D.setHTML list ""
      for_ (A.nub (map _.group es)) \g -> do
        b <- D.createElement "button"
        D.setText b (g <> " (" <> show (A.length (A.filter (\e -> e.group == g) es)) <> ")")
        D.setClass b "tab" true
        D.setClass b "on" (q == "" && g == a)
        D.on b "click" \_ -> do
          Ref.write g active
          Ref.write "" filt
          D.setValue fin ""
          render unit
        D.appendChild tabs b
      let
        hit e = S.contains (Pattern q) (S.toLower e.name) || S.contains (Pattern q) (S.toLower e.group)
        shown = if q == "" then A.filter (\e -> e.group == a) es else A.filter hit es
      for_ shown \e -> do
        b <- D.createElement "button"
        D.setClass b "song" true
        D.setClass b "cur" (e.value == cur)
        D.setText b (if q == "" then e.name else e.group <> " / " <> e.name)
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
