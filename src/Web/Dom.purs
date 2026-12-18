-- | DOM の薄い接続部分
module Web.Dom where

import Prelude

import Data.Nullable (Nullable)
import Data.ArrayBuffer.Types (ArrayBuffer)
import Effect (Effect)

foreign import data Element :: Type
foreign import data Event :: Type
foreign import data File :: Type

type Rect = { left :: Number, top :: Number, width :: Number, height :: Number }

type Touch = { x :: Number, y :: Number, id :: Int }

foreign import qs :: String -> Effect Element
foreign import qsNullable :: String -> Effect (Nullable Element)
foreign import qsa :: String -> Effect (Array Element)
foreign import qsaIn :: Element -> String -> Effect (Array Element)
foreign import qsIn :: Element -> String -> Effect (Nullable Element)
foreign import createElement :: String -> Effect Element
foreign import createSvg :: String -> Effect Element
foreign import appendChild :: Element -> Element -> Effect Unit
foreign import insertBefore :: Element -> Element -> Element -> Effect Unit
foreign import removeEl :: Element -> Effect Unit
foreign import children :: Element -> Effect (Array Element)
foreign import parentEl :: Element -> Effect Element
foreign import setText :: Element -> String -> Effect Unit
foreign import getText :: Element -> Effect String
foreign import setHTML :: Element -> String -> Effect Unit
foreign import setAttr :: Element -> String -> String -> Effect Unit
foreign import getAttr :: Element -> String -> Effect String
foreign import removeAttr :: Element -> String -> Effect Unit
foreign import setStyle :: Element -> String -> String -> Effect Unit
foreign import setClass :: Element -> String -> Boolean -> Effect Unit
foreign import hasClass :: Element -> String -> Effect Boolean
foreign import setClassName :: Element -> String -> Effect Unit
foreign import getValue :: Element -> Effect String
foreign import setValue :: Element -> String -> Effect Unit
foreign import getChecked :: Element -> Effect Boolean
foreign import setChecked :: Element -> Boolean -> Effect Unit
foreign import setDisabled :: Element -> Boolean -> Effect Unit
foreign import setHidden :: Element -> Boolean -> Effect Unit
foreign import getData :: Element -> String -> Effect String
foreign import setData :: Element -> String -> String -> Effect Unit
foreign import setTitle :: Element -> String -> Effect Unit
foreign import focus :: Element -> Effect Unit
foreign import blur :: Element -> Effect Unit
foreign import scrollIntoView :: Element -> Effect Unit
foreign import scrollIntoViewNearest :: Element -> Effect Unit
foreign import rect :: Element -> Effect Rect
foreign import clientWidth :: Element -> Effect Number
foreign import clientHeight :: Element -> Effect Number
foreign import offsetWidth :: Element -> Effect Number
foreign import offsetHeight :: Element -> Effect Number
foreign import scrollWidth :: Element -> Effect Number
foreign import scrollLeft :: Element -> Effect Number
foreign import scrollTop :: Element -> Effect Number
foreign import setScrollLeft :: Element -> Number -> Effect Unit
foreign import setScrollTop :: Element -> Number -> Effect Unit
foreign import isSameEl :: Element -> Element -> Boolean
foreign import activeElement :: Effect Element
foreign import tagName :: Element -> String
foreign import contains :: Element -> Element -> Effect Boolean
foreign import options :: Element -> Effect (Array Element)
foreign import addOption :: Element -> String -> String -> Effect Unit
foreign import addOptGroup :: Element -> String -> Effect Element
foreign import setOptionText :: Element -> String -> String -> Effect Unit
foreign import selectedText :: Element -> Effect String
foreign import getMin :: Element -> Effect Number
foreign import getMax :: Element -> Effect Number
foreign import dispatch :: Element -> String -> Effect Unit
foreign import click :: Element -> Effect Unit

foreign import on :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
-- | preventDefault できるリスナー (passive: false)
foreign import onActive :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
foreign import onWindow :: String -> (Event -> Effect Unit) -> Effect Unit
foreign import onDocument :: String -> (Event -> Effect Unit) -> Effect Unit
foreign import preventDefault :: Event -> Effect Unit
foreign import stopPropagation :: Event -> Effect Unit
foreign import evKey :: Event -> String
foreign import evCode :: Event -> String
-- | Ctrl または Command
foreign import evCtrl :: Event -> Boolean
foreign import evShift :: Event -> Boolean
foreign import evAlt :: Event -> Boolean
foreign import evRepeat :: Event -> Boolean
foreign import evX :: Event -> Number
foreign import evY :: Event -> Number
foreign import evButton :: Event -> Int
foreign import evButtons :: Event -> Int
foreign import evPointerId :: Event -> Int
foreign import evPointerType :: Event -> String
foreign import evDeltaX :: Event -> Number
foreign import evDeltaY :: Event -> Number
foreign import evTarget :: Event -> Element
foreign import evTouches :: Event -> Array Touch
foreign import evChangedTouches :: Event -> Array Touch
foreign import evFiles :: Event -> Array File
foreign import setPointerCapture :: Element -> Int -> Effect Unit
foreign import releasePointerCapture :: Element -> Int -> Effect Unit
foreign import hasPointerCapture :: Element -> Int -> Effect Boolean
foreign import dispatchCustom :: String -> Effect Unit

foreign import devicePixelRatio :: Effect Number
foreign import innerWidth :: Effect Number
foreign import requestAnimationFrame :: (Number -> Effect Unit) -> Effect Unit
foreign import setTimeout :: Int -> Effect Unit -> Effect Int
foreign import clearTimeout :: Int -> Effect Unit
foreign import setInterval :: Int -> Effect Unit -> Effect Int
foreign import clearInterval :: Int -> Effect Unit
foreign import nowMs :: Effect Number
foreign import lsGet :: String -> Effect (Nullable String)
foreign import lsSet :: String -> String -> Effect Boolean
foreign import confirm :: String -> Effect Boolean
foreign import random :: Effect Number
foreign import alert :: String -> Effect Unit
foreign import prompt :: String -> String -> Effect (Nullable String)
foreign import observeResize :: Element -> Effect Unit -> Effect Unit
foreign import setGlobal :: forall a. String -> a -> Effect Unit
foreign import isTouchDevice :: Effect Boolean

foreign import data Blob :: Type
foreign import elementFromPoint :: Number -> Number -> Effect (Nullable Element)
-- | el から上へ sel に合う要素を探し、その属性 k (なければ "")
foreign import closestAttr :: Element -> String -> String -> Effect String
foreign import docHidden :: Effect Boolean
foreign import evType :: Event -> String
foreign import isTyping :: Event -> Boolean
foreign import targetIsRange :: Event -> Boolean
foreign import insertTab :: Element -> Effect Unit
foreign import fileName :: File -> String
foreign import readFileBytes :: File -> (Array Int -> Effect Unit) -> Effect Unit
foreign import decodeUtf8 :: Array Int -> String
foreign import fetchText :: String -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
foreign import downloadText :: String -> String -> String -> Effect Unit
foreign import downloadBytes :: String -> Array Int -> String -> Effect Unit
foreign import downloadBlobImpl :: String -> Blob -> Effect Unit
-- | 文字列の Blob を作って URL (blob:) を返す
foreign import textBlobUrl :: String -> String -> Effect String
-- | ArrayBuffer の中身の Blob (種類 type)
foreign import bufferBlob :: ArrayBuffer -> String -> Blob

-- | セレクタで要素を探してイベントを付ける (イベントの中身は使わない)
on' :: String -> String -> Effect Unit -> Effect Unit
on' sel typ f = do
  el <- qs sel
  on el typ (\_ -> f)
