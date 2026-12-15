-- | 入口: アプリ本体を作り、楽譜エディタをつなぐ
module Main (main) where

import Prelude

import App as App
import Effect (Effect)
import Icons as Icons
import Score.Editor as Editor
import Web.Canvas as C

foreign import exposeIcons
  :: Array String
  -> (C.Ctx -> String -> Number -> Number -> Number -> Effect Unit)
  -> (String -> Int -> Int -> String)
  -> Effect Unit

main :: Effect Unit
main = do
  exposeIcons Icons.iconNames Icons.draw Icons.svgFile
  api <- App.init
  Editor.init api
