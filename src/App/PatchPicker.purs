-- | パートの楽器を選ぶ画面 (系統のタブ + アイコン付きの音色ボタン)。
-- | 値は楽譜エディタの #scPatch (select) に書き戻して change を送る。select をクリックしたときもこの画面を開く。
module App.PatchPicker (initPatchPicker, initPartButtons) where

import Prelude

import Data.Array as A
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Icons as Icons
import Presets (patchFamilies)
import Web.Dom as D

initPatchPicker :: Effect Unit
initPatchPicker = do
  dlg <- D.qs "#patchDlg"
  fams <- D.qs "#patchFams"
  list <- D.qs "#patchList"
  sel <- D.qs "#scPatch"
  active <- Ref.new 0
  isOpen <- Ref.new false
  let
    close :: Effect Unit
    close = do
      Ref.write false isOpen
      D.setHidden dlg true

    render :: Effect Unit
    render = do
      af <- Ref.read active
      cur <- (\v -> fromMaybe (-1) (Int.fromString v)) <$> D.getValue sel
      D.setHTML fams ""
      D.setHTML list ""
      forWithIndex_ (A.take 16 patchFamilies) \f fam -> do
        b <- D.createElement "button"
        D.setClassName b ("tab" <> (if f == af then " on" else ""))
        D.setText b fam
        D.on b "click" \_ -> Ref.write f active *> render
        D.appendChild fams b
      opts <- D.options sel
      for_ opts \o -> do
        v <- D.getValue o
        let i = fromMaybe (-1) (Int.fromString v)
        when (i / 8 == af && i >= 0) do
          t <- D.textOf o
          b <- D.createElement "button"
          D.setClassName b ("song patchbtn" <> (if i == cur then " cur" else ""))
          ic <- D.createElement "span"
          D.setClassName ic "patch-icon"
          D.setHTML ic (Icons.svg (Icons.keyOfPatch i) 26)
          nm <- D.createElement "span"
          D.setClassName nm "pname"
          D.setText nm t
          D.appendChild b ic
          D.appendChild b nm
          D.on b "click" \_ -> do
            D.setValue sel v
            D.dispatch sel "input"
            D.dispatch sel "change"
            close
          D.appendChild list b

    open :: Effect Unit
    open = do
      off <- D.isDisabled sel
      unless off do
        cur <- (\v -> fromMaybe 0 (Int.fromString v)) <$> D.getValue sel
        Ref.write (cur / 8) active
        Ref.write true isOpen
        render
        D.setHidden dlg false
  D.on sel "mousedown" \e -> do
    off <- D.isDisabled sel
    unless off do
      D.preventDefault e
      open
  D.on' "#patchDlgClose" "click" close
  D.on dlg "click" \e -> when (D.isSameEl (D.evTarget e) dlg) close
  D.onWindow "keydown" \e -> do
    o <- Ref.read isOpen
    when (o && D.evKey e == "Escape") close

-- | パートの追加ボタンにアイコンを付ける
initPartButtons :: Effect Unit
initPartButtons = do
  addP <- D.qs "#scAddPart"
  D.setHTML addP ("＋ <span class=\"patch-icon\">" <> Icons.svg "piano" 18 <> "</span> パート")
  addD <- D.qs "#scAddDrum"
  D.setHTML addD ("＋ <span class=\"patch-icon\">" <> Icons.svg "kit" 18 <> "</span> ドラム")
