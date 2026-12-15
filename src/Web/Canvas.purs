-- | Canvas 2D の薄い接続部分
module Web.Canvas where

import Prelude

import Effect (Effect)
import Web.Dom (Element)

foreign import data Ctx :: Type
foreign import data Path2D :: Type

foreign import getContext :: Element -> Effect Ctx
foreign import newCanvas :: Effect Element
foreign import setCanvasSize :: Element -> Int -> Int -> Effect Unit
foreign import canvasWidth :: Element -> Effect Int
foreign import canvasHeight :: Element -> Effect Int
foreign import setFill :: Ctx -> String -> Effect Unit
foreign import setStroke :: Ctx -> String -> Effect Unit
foreign import setLineWidth :: Ctx -> Number -> Effect Unit
foreign import setFont :: Ctx -> String -> Effect Unit
foreign import setTextAlign :: Ctx -> String -> Effect Unit
foreign import setTextBaseline :: Ctx -> String -> Effect Unit
foreign import setLineCap :: Ctx -> String -> Effect Unit
foreign import setLineJoin :: Ctx -> String -> Effect Unit
foreign import setAlpha :: Ctx -> Number -> Effect Unit
foreign import setLineDash :: Ctx -> Array Number -> Effect Unit
foreign import fillRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import strokeRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import clearRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import beginPath :: Ctx -> Effect Unit
foreign import closePath :: Ctx -> Effect Unit
foreign import moveTo :: Ctx -> Number -> Number -> Effect Unit
foreign import lineTo :: Ctx -> Number -> Number -> Effect Unit
foreign import arc :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import arcTo :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import ellipse :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import quadTo :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import bezierTo :: Ctx -> Number -> Number -> Number -> Number -> Number -> Number -> Effect Unit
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
foreign import rotate :: Ctx -> Number -> Effect Unit
foreign import setTransform :: Ctx -> Number -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import drawCanvas :: Ctx -> Element -> Number -> Number -> Effect Unit
foreign import newPath2D :: String -> Path2D
foreign import fillPath :: Ctx -> Path2D -> Effect Unit
foreign import strokePath :: Ctx -> Path2D -> Effect Unit
