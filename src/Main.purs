-- | 入口: アプリ本体を作り、楽譜エディタをつなぐ
module Main (main) where

import Prelude

import App as App
import Effect (Effect)
import Icons as Icons
import Score.Editor as Editor

main :: Effect Unit
main = do
  Icons.exposeIcons
  api <- App.init
  Editor.init api
