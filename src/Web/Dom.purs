-- | DOM と Canvas 2D の薄い接続部分 (FFI。1 つの API を呼ぶだけで、判断や計算は呼ぶ側で行う)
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

-- | 要素の取得・作成・並べ替え。
-- | qs: セレクタで 1 つ探す (無いとエラー)、qsa: 全部、qsIn: 要素の中から探す (無ければ null)
foreign import qs :: String -> Effect Element
foreign import qsa :: String -> Effect (Array Element)
foreign import qsIn :: Element -> String -> Effect (Nullable Element)
foreign import createElement :: String -> Effect Element
foreign import appendChild :: Element -> Element -> Effect Unit
foreign import removeEl :: Element -> Effect Unit
foreign import children :: Element -> Effect (Array Element)
foreign import parentEl :: Element -> Effect Element
-- | 要素の中身・属性・クラス・スタイルの設定 (setText は文字、setHTML は HTML。HTML には外部の文字列を入れない)
foreign import setText :: Element -> String -> Effect Unit
foreign import setHTML :: Element -> String -> Effect Unit
foreign import setAttr :: Element -> String -> String -> Effect Unit
foreign import setStyle :: Element -> String -> String -> Effect Unit
foreign import setClass :: Element -> String -> Boolean -> Effect Unit
foreign import setClassName :: Element -> String -> Effect Unit
-- | 入力欄・選択欄・チェックボックスの値、data 属性、表示・無効の状態
foreign import getValue :: Element -> Effect String
foreign import setValue :: Element -> String -> Effect Unit
foreign import getChecked :: Element -> Effect Boolean
foreign import setChecked :: Element -> Boolean -> Effect Unit
foreign import setDisabled :: Element -> Boolean -> Effect Unit
foreign import setHidden :: Element -> Boolean -> Effect Unit
foreign import getData :: Element -> String -> Effect String
foreign import setData :: Element -> String -> String -> Effect Unit
foreign import setTitle :: Element -> String -> Effect Unit
-- | フォーカス・スクロール・大きさ・位置の取得と設定 (clientWidth は内側、offsetWidth は枠込み)
foreign import focus :: Element -> Effect Unit
foreign import blur :: Element -> Effect Unit
foreign import scrollIntoView :: Element -> Effect Unit
foreign import rect :: Element -> Effect Rect
foreign import clientWidth :: Element -> Effect Number
foreign import clientHeight :: Element -> Effect Number
foreign import offsetWidth :: Element -> Effect Number
foreign import offsetHeight :: Element -> Effect Number
foreign import scrollLeft :: Element -> Effect Number
foreign import scrollTop :: Element -> Effect Number
foreign import setScrollLeft :: Element -> Number -> Effect Unit
foreign import setScrollTop :: Element -> Number -> Effect Unit
-- | 要素の比較・包含・選択欄 (select) の項目の操作・イベントの発火
foreign import isSameEl :: Element -> Element -> Boolean
foreign import activeElement :: Effect Element
foreign import contains :: Element -> Element -> Effect Boolean
foreign import options :: Element -> Effect (Array Element)
foreign import addOption :: Element -> String -> String -> Effect Unit
foreign import addOptGroup :: Element -> String -> Effect Element
foreign import setOptionText :: Element -> String -> String -> Effect Unit
foreign import selectedText :: Element -> Effect String
foreign import isDisabled :: Element -> Effect Boolean
foreign import textOf :: Element -> Effect String
foreign import getMin :: Element -> Effect Number
foreign import getMax :: Element -> Effect Number
foreign import dispatch :: Element -> String -> Effect Unit
foreign import click :: Element -> Effect Unit

-- | イベントの登録 (on: 要素、onWindow: window)
foreign import on :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
-- | preventDefault できるリスナー (passive: false)
foreign import onActive :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
foreign import onWindow :: String -> (Event -> Effect Unit) -> Effect Unit
-- | イベントの中身を読む (キー・マウス・ポインタ・ホイール・ファイルの情報)。
-- | evKey は文字、evCode はキーの物理的な位置 (レイアウトによらない)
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
foreign import evPointerId :: Event -> Int
foreign import evPointerType :: Event -> String
foreign import evDeltaX :: Event -> Number
foreign import evDeltaY :: Event -> Number
foreign import evTarget :: Event -> Element
foreign import evFiles :: Event -> Array File
-- | ポインタを要素に捕まえる (要素の外に出ても、離すまで move・up を受け取る。ドラッグ用)
foreign import setPointerCapture :: Element -> Int -> Effect Unit
foreign import releasePointerCapture :: Element -> Int -> Effect Unit
foreign import hasPointerCapture :: Element -> Int -> Effect Boolean

-- | ブラウザの機能: 画面の倍率、アニメーションフレーム、タイマー、localStorage (lsGet / lsSet)、確認・入力のダイアログ、乱数、要素の大きさの監視
foreign import devicePixelRatio :: Effect Number
foreign import requestAnimationFrame :: (Number -> Effect Unit) -> Effect Unit
foreign import setTimeout :: Int -> Effect Unit -> Effect Int
foreign import clearTimeout :: Int -> Effect Unit
foreign import setInterval :: Int -> Effect Unit -> Effect Int
foreign import clearInterval :: Int -> Effect Unit
foreign import lsGet :: String -> Effect (Nullable String)
foreign import lsSet :: String -> String -> Effect Boolean
foreign import confirm :: String -> Effect Boolean
foreign import random :: Effect Number
foreign import prompt :: String -> String -> Effect (Nullable String)
foreign import alert :: String -> Effect Unit
foreign import observeResize :: Element -> Effect Unit -> Effect Unit
foreign import setGlobal :: forall a. String -> a -> Effect Unit

-- | そのほか: 座標から要素を探す、タブが隠れているか、キー入力中か、Tab の挿入、ファイルの読み込み、
-- | ネットワークからの読み込み (fetchText)、ファイルとしてのダウンロード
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
-- | 文字列 (1 つ目) を種類 (2 つ目) の data: URL にする
foreign import textDataUrl :: String -> String -> String
-- | ArrayBuffer の中身の Blob (種類 type)
foreign import bufferBlob :: ArrayBuffer -> String -> Blob

-- | セレクタで要素を探してイベントを付ける (イベントの中身は使わない)
on' :: String -> String -> Effect Unit -> Effect Unit
on' sel typ f = do
  el <- qs sel
  on el typ (\_ -> f)

-- | テスト用: window.FMScore.score で今の値 (楽譜) を見られるようにする
foreign import setScoreGlobal :: forall a. Effect a -> Effect Unit

-- ================================================================== Canvas 2D

foreign import data Ctx :: Type
foreign import data Path2D :: Type

foreign import getContext :: Element -> Effect Ctx
foreign import newCanvas :: Effect Element
foreign import setCanvasSize :: Element -> Int -> Int -> Effect Unit
foreign import setFill :: Ctx -> String -> Effect Unit
foreign import setStroke :: Ctx -> String -> Effect Unit
foreign import setLineWidth :: Ctx -> Number -> Effect Unit
foreign import setFont :: Ctx -> String -> Effect Unit
foreign import setTextAlign :: Ctx -> String -> Effect Unit
foreign import setTextBaseline :: Ctx -> String -> Effect Unit
foreign import setLineCap :: Ctx -> String -> Effect Unit
foreign import setLineJoin :: Ctx -> String -> Effect Unit
foreign import fillRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import strokeRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import clearRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import beginPath :: Ctx -> Effect Unit
foreign import closePath :: Ctx -> Effect Unit
foreign import moveTo :: Ctx -> Number -> Number -> Effect Unit
foreign import lineTo :: Ctx -> Number -> Number -> Effect Unit
foreign import arc :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import arcTo :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import quadTo :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import rectPath :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import fill :: Ctx -> Effect Unit
foreign import stroke :: Ctx -> Effect Unit
foreign import clip :: Ctx -> Effect Unit
foreign import fillText :: Ctx -> String -> Number -> Number -> Effect Unit
foreign import measureText :: Ctx -> String -> Effect Number
foreign import save :: Ctx -> Effect Unit
foreign import restore :: Ctx -> Effect Unit
foreign import translate :: Ctx -> Number -> Number -> Effect Unit
foreign import scale :: Ctx -> Number -> Number -> Effect Unit
foreign import setTransform :: Ctx -> Number -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import drawCanvas :: Ctx -> Element -> Number -> Number -> Effect Unit
foreign import fillPath :: Ctx -> Path2D -> Effect Unit
foreign import strokePath :: Ctx -> Path2D -> Effect Unit
