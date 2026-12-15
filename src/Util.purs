-- | 小さな補助関数
module Util where

import Prelude

import Data.Array as A
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as N
import Effect (Effect)

-- | i 番目の文字コード (範囲外なら -1)
foreign import codeAt :: Int -> String -> Int
foreign import parseFloatImpl :: String -> Number
foreign import toFixedImpl :: Int -> Number -> String
foreign import isFiniteNum :: Number -> Boolean
-- | 安定ソート (数値のキー)
foreign import sortByNumImpl :: forall a. (a -> Number) -> Array a -> Array a
-- | 安定ソート (比較関数が負・0・正の数を返す)
foreign import sortWithImpl :: forall a. (a -> a -> Number) -> Array a -> Array a
foreign import jsonStringify :: forall a. a -> String
foreign import jsonStringifyPretty :: forall a. a -> String
foreign import fromCharCodes :: Array Int -> String
foreign import unsafeLog :: forall a. a -> Effect Unit

parseNum :: String -> Maybe Number
parseNum s = let x = parseFloatImpl s in if isFiniteNum x then Just x else Nothing

toFixed :: Int -> Number -> String
toFixed = toFixedImpl

sortOnNum :: forall a. (a -> Number) -> Array a -> Array a
sortOnNum = sortByNumImpl

clampI :: Int -> Int -> Int -> Int
clampI lo hi x = max lo (min hi x)

clampN :: Number -> Number -> Number -> Number
clampN lo hi x = max lo (min hi x)

-- | JS の x | 0 (小数点以下切り捨て、範囲外は 0)
truncI :: Number -> Int
truncI x = fromMaybe 0 (Int.fromNumber (if x < 0.0 then N.ceil x else N.floor x))

toN :: Int -> Number
toN = Int.toNumber

-- | 小数があれば最大 3 桁、なければ整数で
fmtNum :: Number -> String
fmtNum x =
  let r = N.round (x * 1000.0) / 1000.0
  in if r == N.floor r then show (truncI r) else trimZ (toFixed 3 r)

foreign import trimZ :: String -> String

-- | 割り算の余り (常に 0 以上)
modP :: Int -> Int -> Int
modP a m = ((a `mod` m) + m) `mod` m

-- | 切り捨ての割り算 (負の数も小さい方へ)
divF :: Int -> Int -> Int
divF a b = Int.floor (toN a / toN b)

-- | 配列の i 番目 (範囲外は既定値)
at :: forall a. a -> Int -> Array a -> a
at d i xs = fromMaybe d (A.index xs i)

-- | JS の String(x) と同じ書き方
foreign import numStr :: Number -> String
