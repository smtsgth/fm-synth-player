-- | 楽器のアイコン (色付き)
-- |
-- | 音色の系統 (8 音色ずつ、patchFamilies と同じ並び) ごとのアイコンと、ドラム用のアイコン。
-- | 24×24 の枠に、重ねて描く層 (塗り fill・線 stroke・線の太さの倍率 w) で定義する。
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
import Data.Maybe (fromMaybe)
import Data.Number as N
import Data.String as S
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Util (toFixed, toN, numStr)
import Web.Canvas as C

type Layer = { d :: String, fill :: String, stroke :: String, w :: Number }

foreign import pathBBox :: String -> { x :: Number, y :: Number, width :: Number, height :: Number }
foreign import cachedPath :: String -> C.Path2D

-- | 線の太さ (24 の枠で描いたとき)
sw :: Number
sw = 1.8

-- | 塗り・線 ("" なら描かない)・線の太さの倍率
mk :: String -> String -> String -> Number -> Layer
mk d fill stroke w = { d, fill, stroke, w }

icons :: Array (Tuple String (Array Layer))
icons =
  [ Tuple "piano"
    [ mk "M3 6h18v12H3z" "#fffdf5" "#3b3030" 1.0
    , mk "M3 6h18v2.2H3z" "#dc2626" "" 1.0
    , mk "M9 13v5 M15 13v5" "" "#3b3030" 1.0
    , mk "M6.5 8.2h3V13h-3z M14.5 8.2h3V13h-3z" "#1f2933" "" 1.0
    , mk "M3 6h18v12H3z" "" "#3b3030" 1.0
    ]
  , Tuple "mallet"
    [ mk "M3 10h4v9H3z" "#ef4444" "#374151" 1.0
    , mk "M9.5 8h4v11h-4z" "#f59e0b" "#374151" 1.0
    , mk "M16 6h4v13h-4z" "#10b981" "#374151" 1.0
    , mk "M21 2l-6 6" "" "#92400e" 1.0
    , mk "M19.6 1.4a1.6 1.6 0 1 0 3.2 0a1.6 1.6 0 1 0-3.2 0" "#dc2626" "" 1.0
    ]
  , Tuple "organ"
    [ mk "M5 21V11a1 1 0 0 1 2 0v10z" "#fcd34d" "#92400e" 1.0
    , mk "M9 21V7a1 1 0 0 1 2 0v14z" "#fbbf24" "#92400e" 1.0
    , mk "M13 21V5a1 1 0 0 1 2 0v16z" "#fcd34d" "#92400e" 1.0
    , mk "M17 21V9a1 1 0 0 1 2 0v12z" "#fbbf24" "#92400e" 1.0
    , mk "M3 21h18" "" "#92400e" 1.0
    ]
  , Tuple "guitar"
    [ mk "M11.5 12.5L19 5" "" "#7c2d12" 1.6
    , mk "M17.5 3.5l3 3" "" "#7c2d12" 1.4
    , mk "M3.5 15.5a5 5 0 1 0 10 0a5 5 0 1 0-10 0" "#f59e0b" "#7c2d12" 1.0
    , mk "M7.3 15.5a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0-2.4 0" "#451a03" "" 1.0
    , mk "M6 18l5-5" "" "#fde68a" 0.6
    ]
  , Tuple "bass"
    [ mk "M9 15L21 3 M10.5 16.5L22.5 4.5" "" "#78350f" 1.0
    , mk "M3 17.5a4 4 0 1 0 8 0a4 4 0 1 0-8 0" "#ef4444" "#450a0a" 1.0
    , mk "M5 19.5l4-4" "" "#fecaca" 0.7
    , mk "M20 1.5l3 3-1 1-3-3z" "#450a0a" "#450a0a" 0.6
    ]
  , Tuple "violin"
    [ mk "M12 2v5" "" "#431407" 1.3
    , mk "M12 7c-3 0-4 2-2.5 4-2.5 1.5-2.5 6.5 2.5 7.5 5-1 5-6 2.5-7.5 1.5-2 .5-4-2.5-4z" "#c2410c" "#431407" 1.0
    , mk "M10.5 14h3" "" "#fed7aa" 0.8
    , mk "M3 21L21 5" "" "#a16207" 0.9
    ]
  , Tuple "ensemble"
    [ mk "M10.5 20c0-4 2.5-6 5.5-6s5.5 2 5.5 6z" "#f9a8d4" "#831843" 1.0
    , mk "M13 8.5a3 3 0 1 0 6 0a3 3 0 1 0-6 0" "#fbcfe8" "#831843" 1.0
    , mk "M2.5 20c0-4 2.5-6 5.5-6s5.5 2 5.5 6z" "#93c5fd" "#1e3a8a" 1.0
    , mk "M5 8.5a3 3 0 1 0 6 0a3 3 0 1 0-6 0" "#dbeafe" "#1e3a8a" 1.0
    ]
  , Tuple "brass"
    [ mk "M2 12h12 M4 8h9" "" "#92400e" 1.6
    , mk "M2 12h12 M4 8h9" "" "#fcd34d" 0.7
    , mk "M5.5 12V8 M8.5 12V8 M11.5 12V8" "" "#92400e" 1.0
    , mk "M14 10l7-5v14l-7-5z" "#fbbf24" "#92400e" 1.0
    ]
  , Tuple "reed"
    [ mk "M9 3v11a5 5 0 0 0 10 0V9" "" "#78350f" 2.2
    , mk "M9 3v11a5 5 0 0 0 10 0V9" "" "#f2c14e" 1.2
    , mk "M6 3h5" "" "#1f2933" 1.0
    , mk "M16.5 9h5" "" "#78350f" 1.0
    , mk "M7.8 6.3h2.4v2.2H7.8z M7.8 10.3h2.4v2.2H7.8z" "#78350f" "" 1.0
    ]
  , Tuple "pipe"
    [ mk "M2.5 19.5l2 2L19.5 6.5l-2-2z" "#e2e8f0" "#334155" 1.0
    , mk "M17.5 4.5l2.5-2.5 2 2-2.5 2.5z" "#94a3b8" "#334155" 1.0
    , mk "M7.9 15.1a1 1 0 1 0 2 0a1 1 0 1 0-2 0 M10.9 12.1a1 1 0 1 0 2 0a1 1 0 1 0-2 0 M13.9 9.1a1 1 0 1 0 2 0a1 1 0 1 0-2 0" "#334155" "" 1.0
    ]
  , Tuple "lead"
    [ mk "M2 17L8 7v10z M8 17l6-10v10z M14 17l6-10v10z" "#ddd6fe" "" 1.0
    , mk "M2 17L8 7v10l6-10v10l6-10v10" "" "#7c3aed" 1.2
    ]
  , Tuple "pad"
    [ mk "M2 11c2.5-5 5-5 7.5 0s5 5 7.5 0 3.5-3 5-3" "" "#0ea5e9" 1.3
    , mk "M2 16c2.5-3.5 5-3.5 7.5 0s5 3.5 7.5 0 3.5-2 5-2" "" "#a78bfa" 1.3
    ]
  , Tuple "sparkle"
    [ mk "M6 6l2.8 2.8 M15.2 15.2L18 18 M18 6l-2.8 2.8 M8.8 15.2L6 18" "" "#ec4899" 1.0
    , mk "M12 3v5 M12 16v5 M3 12h5 M16 12h5" "" "#f59e0b" 1.2
    , mk "M10 12a2 2 0 1 0 4 0a2 2 0 1 0-4 0" "#facc15" "#f97316" 0.7
    ]
  , Tuple "ethnic"
    [ mk "M12 2v12" "" "#78350f" 1.4
    , mk "M10 3.5h4 M10 6h4" "" "#1f2933" 1.0
    , mk "M7.5 14h9v7h-9z" "#fde68a" "#78350f" 1.0
    , mk "M12 14v7" "" "#78350f" 0.7
    ]
  , Tuple "drum"
    [ mk "M8 2.5l3.5 5 M16 2.5l-3.5 5" "" "#92400e" 1.0
    , mk "M4 9v7a8 3 0 0 0 16 0V9a8 3 0 0 1-16 0z" "#ef4444" "#7f1d1d" 1.0
    , mk "M8 12v6 M16 12v6" "" "#fecaca" 0.8
    , mk "M4 9a8 3 0 1 0 16 0a8 3 0 1 0-16 0" "#fef3c7" "#7f1d1d" 1.0
    ]
  , Tuple "sfx"
    [ mk "M3 9h4l5-4v14l-5-4H3z" "#64748b" "#1e293b" 1.0
    , mk "M15.5 8.5a4.5 4.5 0 0 1 0 7" "" "#22c55e" 1.2
    , mk "M18.5 5.5a8.5 8.5 0 0 1 0 13" "" "#3b82f6" 1.2
    ]
  , Tuple "bell"
    [ mk "M12 1v2" "" "#92400e" 1.0
    , mk "M10 20a2 2 0 0 0 4 0z" "#b45309" "#92400e" 1.0
    , mk "M12 3c-4 0-6 3-6 7v4l-2 3h16l-2-3v-4c0-4-2-7-6-7z" "#fbbf24" "#92400e" 1.0
    , mk "M9 6.5c-.8 1-1.2 2.2-1.2 3.5" "" "#fef3c7" 0.8
    ]
  , Tuple "square"
    [ mk "M6 16V8h6v8z M18 16V8h4v8z" "#d1fae5" "" 1.0
    , mk "M2 16h4V8h6v8h6V8h4" "" "#059669" 1.2
    ]
  , Tuple "chip"
    [ mk "M6.5 7.5h11a4.5 4.5 0 0 1 4.5 4.5v1.5a4 4 0 0 1-7.2 2.4H9.2A4 4 0 0 1 2 13.5V12a4.5 4.5 0 0 1 4.5-4.5z" "#a78bfa" "#3b0764" 1.0
    , mk "M7.5 10v5 M5 12.5h5" "" "#1f2933" 1.2
    , mk "M15 11.5a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0-2.4 0" "#ef4444" "" 1.0
    , mk "M17.6 14a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0-2.4 0" "#facc15" "" 1.0
    ]
  , Tuple "cloud"
    [ mk "M7 18.5h10.5a4 4 0 0 0 .5-8 6 6 0 0 0-11.6-1.2A4.6 4.6 0 0 0 7 18.5z" "#e0f2fe" "#0369a1" 1.0
    , mk "M9 15.5h7" "" "#7dd3fc" 0.9
    ]
  , Tuple "kit"
    [ mk "M18 5v16" "" "#475569" 1.0
    , mk "M14 5h8" "" "#ca8a04" 1.5
    , mk "M2.5 14v4.5a6 2.4 0 0 0 12 0V14a6 2.4 0 0 1-12 0z" "#3b82f6" "#1e3a8a" 1.0
    , mk "M2.5 14a6 2.4 0 1 0 12 0a6 2.4 0 1 0-12 0" "#eff6ff" "#1e3a8a" 1.0
    , mk "M4.5 3.5L8 11 M12.5 3.5L9 11" "" "#92400e" 1.0
    ]
  ]

iconNames :: Array String
iconNames = map fst icons

-- | 音色の系統 (patchFamilies の順) → アイコン
family :: Array String
family = [ "piano", "mallet", "organ", "guitar", "bass", "violin", "ensemble", "brass", "reed", "pipe"
  , "lead", "pad", "sparkle", "ethnic", "drum", "sfx", "bell", "square", "chip", "cloud" ]

keyOf :: String -> String
keyOf k = if A.elem k iconNames then k else "piano"

-- | 音色番号から (160 以上はドラム。48〜51 の Strings 系は弦楽器の絵にする)
keyOfPatch :: Int -> String
keyOfPatch p
  | p >= 160 = "kit"
  | p >= 48 && p <= 51 = "violin"
  | otherwise = fromMaybe "piano" (A.index family (p / 8))

layersOf :: String -> Array Layer
layersOf k = fromMaybe [] (snd <$> A.find (\t -> fst t == k) icons)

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

draw :: C.Ctx -> String -> Number -> Number -> Number -> Effect Unit
draw c k0 x y size = do
  let
    k = keyOf k0
    bx = boxOf k
    s = size / bx.size
    u = (sw * bx.size) / 24.0
  C.save c
  C.translate c x y
  C.scale c s s
  C.translate c (-bx.x) (-bx.y)
  C.setLineCap c "round"
  C.setLineJoin c "round"
  for_ (layersOf k) \l -> do
      let p = cachedPath l.d
      when (l.fill /= "") do
        C.setFill c l.fill
        C.fillPath c p
      when (l.stroke /= "") do
        C.setStroke c l.stroke
        C.setLineWidth c (u * l.w)
        C.strokePath c p
  C.restore c

foreign import exposeIconsImpl
  :: Array String
  -> (C.Ctx -> String -> Number -> Number -> Number -> Effect Unit)
  -> (String -> Int -> Int -> String)
  -> Effect Unit

-- | 開発用ツール (tools/make-icons.js) からアイコンを描けるように window.FMIcons に出す
exposeIcons :: Effect Unit
exposeIcons = exposeIconsImpl iconNames draw svgFile
