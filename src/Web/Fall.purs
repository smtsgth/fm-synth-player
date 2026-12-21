-- | 鍵盤の上を落ちてくるピアノロール
module Web.Fall where

import Prelude

import Effect (Effect)
import Mml as Mml

foreign import setNotes :: Array Mml.Event -> (String -> String) -> Effect Unit
foreign import draw :: Int -> Int -> Number -> Number -> Boolean -> Number -> Effect Unit
