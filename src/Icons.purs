-- | 楽器のアイコン (色付き)
-- |
-- | 音色の系統 (8 音色ずつ、patchFamilies と同じ並び) ごとのアイコンと、ドラム用のアイコン。
-- | 図形と対応表は src/Icons.json にある (24×24 の枠に、層を重ねて描く形)。このモジュールは描き方を受け持つ。
-- | 表示するときは絵の実際の範囲を測り、枠いっぱいに合わせる。
module Icons
  ( Layer
  , icons
  , iconNames
  , keyOf
  , keyOfPatch
  , svg
  , svgFile
  , draw
  , family
  , exposeIcons
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (foldl, for_)
import Data.Maybe (fromMaybe, maybe)
import Data.Number as N
import Data.String as S
import Effect (Effect)
import Presets (drumFirst, extFirst, familySize)
import Util (toFixed, toN, numStr)
import Web.Dom as D

type Layer = { d :: String, fill :: String, stroke :: String, w :: Number }

foreign import pathBBox :: String -> { x :: Number, y :: Number, width :: Number, height :: Number }
foreign import cachedPath :: String -> D.Path2D

-- | 線の太さ (24 の枠で描いたとき)
sw :: Number
sw = 1.8

-- | 図形の一覧と、音色番号との対応表 (src/Icons.json を tools/gen_data.mjs がまとめたもの)
-- |   icons: アイコン名と、重ねて描く層 (SVG パスの d・塗り fill・線 stroke・線の太さの倍率 w。"" は描かない)
-- |   family: 音色の系統 (patchFamilies の順) → アイコン名
-- |   gm: GM 104〜127 (民族楽器・パーカッシブ・効果音) の 1 音色ごとのアイコン名
-- |   drums: ドラム音色 (160〜、Presets の並び順) ごとのアイコン名
foreign import iconData
  :: { icons :: Array { name :: String, layers :: Array Layer }
     , family :: Array String
     , gm :: Array String
     , drums :: Array String
     }

-- | アイコン名 → 重ねて描く層。24×24 の枠で描く
icons :: Array { name :: String, layers :: Array Layer }
icons = iconData.icons

-- | アイコン名の一覧
iconNames :: Array String
iconNames = map _.name icons

-- | 音色の系統 (patchFamilies の順) → アイコン
family :: Array String
family = iconData.family

-- | 名前がアイコンの中にあればそのまま、無ければ "piano"
keyOf :: String -> String
keyOf k = if A.elem k iconNames then k else "piano"

-- | iconData.gm の先頭の音色番号 (GM の民族楽器から)
gmKeysFirst :: Int
gmKeysFirst = 104

-- | GM のストリングス系 (48〜51) は、弦楽器の絵にする
stringsFirst :: Int
stringsFirst = 48

stringsLast :: Int
stringsLast = 51

-- | 音色番号から (ドラムと、民族楽器から後の GM は 1 音色ごと、ほかは系統ごとの絵)
keyOfPatch :: Int -> String
keyOfPatch p
  | p >= drumFirst = fromMaybe "kit" (A.index iconData.drums (p - drumFirst))
  | p >= gmKeysFirst && p < extFirst = fromMaybe "ethnic" (A.index iconData.gm (p - gmKeysFirst))
  | p >= stringsFirst && p <= stringsLast = "violin"
  | otherwise = fromMaybe "piano" (A.index family (p / familySize))

-- | アイコン名の層 (無ければ空)
layersOf :: String -> Array Layer
layersOf k = maybe [] _.layers (A.find (\i -> i.name == k) icons)

-- | 絵の実際の範囲 (線の太さ込み) を測り、枠いっぱいに合わせる正方形の範囲を求める
boxOf :: String -> { x :: Number, y :: Number, size :: Number }
boxOf k =
  let
    r = foldl
      ( \acc l ->
          let
            b = pathBBox l.d
            half = if l.stroke /= "" then (sw * l.w) / 2.0 else 0.0
          in
            { x0: min acc.x0 (b.x - half), y0: min acc.y0 (b.y - half), x1: max acc.x1 (b.x + b.width + half), y1: max acc.y1 (b.y + b.height + half) }
      )
      { x0: inf, y0: inf, x1: -inf, y1: -inf }
      (layersOf k)
    bb = if r.x1 > r.x0 && r.y1 > r.y0 then { x: r.x0, y: r.y0, width: r.x1 - r.x0, height: r.y1 - r.y0 } else { x: 0.0, y: 0.0, width: 24.0, height: 24.0 }
    size = max bb.width bb.height + 0.4
  in
    { x: bb.x + bb.width / 2.0 - size / 2.0, y: bb.y + bb.height / 2.0 - size / 2.0, size }
  where
  inf = 1.0e9

-- | 線の太さは表示の大きさに対して一定 (枠いっぱいに拡大しても太くなりすぎない)
body :: String -> { x :: Number, y :: Number, size :: Number } -> String
body k bx =
  let unit = (sw * bx.size) / 24.0
  in S.joinWith "" $ layersOf k <#> \l ->
    "<path d=\"" <> l.d <> "\" fill=\"" <> (if l.fill == "" then "none" else l.fill) <> "\""
      <> (if l.stroke /= "" then " stroke=\"" <> l.stroke <> "\" stroke-width=\"" <> toFixed 3 (unit * l.w) <> "\" stroke-linecap=\"round\" stroke-linejoin=\"round\"" else "")
      <> "/>"

-- | DOM に入れる SVG 文字列
svg :: String -> Int -> String
svg k0 size =
  let
    k = keyOf k0
    bx = boxOf k
    vb = S.joinWith " " (map (toFixed 2) [ bx.x, bx.y, bx.size, bx.size ])
  in
    "<svg class=\"ficon\" viewBox=\"" <> vb <> "\" width=\"" <> show size <> "\" height=\"" <> show size <> "\" aria-hidden=\"true\">" <> body k bx <> "</svg>"

-- | 単独の SVG ファイル (size px の枠に余白 pad px)
svgFile :: String -> Int -> Int -> String
svgFile k0 size pad =
  let
    k = keyOf k0
    bx = boxOf k
    m = (bx.size * toN pad) / (toN size - toN pad * 2.0)
    vb = S.joinWith " " (map (\v -> numStr (N.round (v * 1000.0) / 1000.0)) [ bx.x - m, bx.y - m, bx.size + m * 2.0, bx.size + m * 2.0 ])
  in
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"" <> vb <> "\" width=\"" <> show size <> "\" height=\"" <> show size <> "\">\n  "
      <> S.replaceAll (S.Pattern "/><") (S.Replacement "/>\n  <") (body k bx) <> "\n</svg>\n"

-- | アイコンをキャンバスに描く (k0 は名前、x y は左上、size は一辺)
draw :: D.Ctx -> String -> Number -> Number -> Number -> Effect Unit
draw c k0 x y size = do
  let
    k = keyOf k0
    bx = boxOf k
    s = size / bx.size
    u = (sw * bx.size) / 24.0
  D.save c
  D.translate c x y
  D.scale c s s
  D.translate c (-bx.x) (-bx.y)
  D.setLineCap c "round"
  D.setLineJoin c "round"
  for_ (layersOf k) \l -> do
      let p = cachedPath l.d
      when (l.fill /= "") do
        D.setFill c l.fill
        D.fillPath c p
      when (l.stroke /= "") do
        D.setStroke c l.stroke
        D.setLineWidth c (u * l.w)
        D.strokePath c p
  D.restore c

foreign import exposeIconsImpl
  :: Array String
  -> (D.Ctx -> String -> Number -> Number -> Number -> Effect Unit)
  -> (String -> Int -> Int -> String)
  -> Effect Unit

-- | 開発用ツール (tools/make-icons.js) からアイコンを描けるように window.FMIcons に出す
exposeIcons :: Effect Unit
exposeIcons = exposeIconsImpl iconNames draw svgFile
