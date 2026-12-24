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
import Presets (drumFirst, extFirst, familySize)
import Util (toFixed, toN, numStr)
import Web.Dom as D

type Layer = { d :: String, fill :: String, stroke :: String, w :: Number }

foreign import pathBBox :: String -> { x :: Number, y :: Number, width :: Number, height :: Number }
foreign import cachedPath :: String -> D.Path2D

-- | 線の太さ (24 の枠で描いたとき)
sw :: Number
sw = 1.8

-- | 塗り・線 ("" なら描かない)・線の太さの倍率
mk :: String -> String -> String -> Number -> Layer
mk d fill stroke w = { d, fill, stroke, w }

-- | アイコン名 → 重ねて描く層 (SVG パスの d・塗り・線・線の太さ)。24×24 の枠で描く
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
  , Tuple "sitar"
    [mk "M12 2v10" "" "#78350f" 1.2
    , mk "M10.5 4h3M10.5 6.5h3M10.5 9h3" "" "#1f2933" 0.9
    , mk "M7 16.5a5 5 0 1 0 10 0a5 5 0 1 0 -10 0" "#f59e0b" "#78350f" 1.0
    , mk "M10 16.5a2 2 0 1 0 4 0a2 2 0 1 0 -4 0" "#451a03" "" 1.0
    , mk "M12 12v9" "" "#fde68a" 0.5
    ]
  , Tuple "banjo"
    [mk "M12 11L21 2" "" "#78350f" 1.4
    , mk "M2 16a6 6 0 1 0 12 0a6 6 0 1 0 -12 0" "#fff7ed" "#78350f" 1.0
    , mk "M4.5 16a3.5 3.5 0 1 0 7.0 0a3.5 3.5 0 1 0 -7.0 0" "" "#9ca3af" 0.7
    , mk "M5 19l6-6M4 15l8 0" "" "#92400e" 0.6
    , mk "M19 1.5l3 3" "" "#78350f" 1.2
    ]
  , Tuple "shamisen"
    [mk "M11 11L21 1" "" "#431407" 1.2
    , mk "M4 13l6-4 5 5-4 6z" "#fef3c7" "#431407" 1.0
    , mk "M7 14l4 4" "" "#431407" 0.7
    , mk "M16 18l4 2-1 2-4-2z" "#fcd34d" "#92400e" 0.8
    ]
  , Tuple "koto"
    [ mk "M1.5 7c-1 .5-1 7.5 0 8" "" "#5b3a1a" 1.0
    , mk "M2 7h20v8H2z" "#d6a461" "#5b3a1a" 1.0
    , mk "M2 7h20v1.6H2z" "#e8be82" "" 1.0
    , mk "M2 9.5h20M2 11h20M2 12.5h20M2 14h20" "" "#fff7ed" 0.45
    , mk "M5 8.200000000000001l.9 1.1-.9 1.1-.9-1.1zM8.5 9.1l.9 1.1-.9 1.1-.9-1.1zM12 10.0l.9 1.1-.9 1.1-.9-1.1zM15.5 10.9l.9 1.1-.9 1.1-.9-1.1zM19 11.8l.9 1.1-.9 1.1-.9-1.1z" "#fff" "#5b3a1a" 0.5
    , mk "M5 15v5M19 15v5" "" "#5b3a1a" 1.3
    , mk "M22 8.5h1.5M22 10.5h1.5M22 12.5h1.5" "" "#92400e" 0.9
    ]
  , Tuple "kalimba"
    [mk "M4 5h16v15H4z" "#d6a461" "#5b3a1a" 1.0
    , mk "M7 5v8M9.5 5v11M12 5v13M14.5 5v11M17 5v8" "" "#475569" 1.3
    , mk "M6 5h12" "" "#1f2933" 1.2
    , mk "M10.8 19a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0 -2.4 0" "#451a03" "" 1.0
    ]
  , Tuple "bagpipe"
    [mk "M7 5v6M12 3v8M17 6v5" "" "#78350f" 1.3
    , mk "M4 12c0-3 4-3 8-3s8 0 8 3c0 4-4 7-8 7s-8-3-8-7z" "#16a34a" "#14532d" 1.0
    , mk "M12 19v3" "" "#78350f" 1.2
    , mk "M6.5 7h1M11.5 5h1M16.5 8h1" "" "#facc15" 1.5
    ]
  , Tuple "shanai"
    [mk "M4 20L15 9l3 3L7 23z" "#d6a461" "#5b3a1a" 1.0
    , mk "M15 9l5-5 3 3-5 5z" "#fbbf24" "#92400e" 1.0
    , mk "M8.5 16.5l1 1M11 14l1 1" "" "#1f2933" 1.4
    ]
  , Tuple "tinkle"
    [mk "M8 4c-3 0-4 2-4 5v3l-1.5 2h11L12 12V9c0-3-1-5-4-5z" "#fde047" "#92400e" 0.9
    , mk "M16 9c-2.5 0-3.5 2-3.5 4.5v2.5L11 18h10l-1.5-2v-2.5c0-2.5-1-4.5-3.5-4.5z" "#fbbf24" "#92400e" 0.9
    , mk "M6 17a2 2 0 0 0 4 0M14 19.5a2 2 0 0 0 4 0" "#b45309" "#92400e" 0.7
    ]
  , Tuple "agogo"
    [mk "M6 18c0-6 1-11 3-13l3 1c-1 3-1 8-1 13z" "#fbbf24" "#92400e" 1.0
    , mk "M15 20c0-5 1-9 3-11l3 1c-1 3-1 6-1 10z" "#f59e0b" "#92400e" 1.0
    , mk "M9 6c3-4 8-3 9 3" "" "#92400e" 1.1
    ]
  , Tuple "steel"
    [mk "M3 8h18l-2 12H5z" "#94a3b8" "#334155" 1.0
    , mk "M3 8a9 3 0 1 0 18 0a9 3 0 1 0-18 0" "#cbd5e1" "#334155" 1.0
    , mk "M6.4 8a1.6 1.6 0 1 0 3.2 0a1.6 1.6 0 1 0 -3.2 0" "" "#475569" 0.7
    , mk "M11.4 7.2a1.6 1.6 0 1 0 3.2 0a1.6 1.6 0 1 0 -3.2 0" "" "#475569" 0.7
    , mk "M15.8 8.6a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0 -2.4 0" "" "#475569" 0.7
    , mk "M18 2l-5 5M21 3l-5 4" "" "#92400e" 1.0
    ]
  , Tuple "woodblock"
    [mk "M3 9h18v10H3z" "#d6a461" "#5b3a1a" 1.0
    , mk "M3 9l3-3h15l-3 3" "#e8be82" "#5b3a1a" 0.9
    , mk "M6 13h12" "" "#5b3a1a" 1.6
    , mk "M17 2l5 3M17 2l-3 5" "" "#92400e" 1.1
    ]
  , Tuple "taiko"
    [mk "M3 6v12c0 2 4 3 9 3s9-1 9-3V6c0-2-4-3-9-3S3 4 3 6z" "#b91c1c" "#450a0a" 1.0
    , mk "M3 6c0 2 4 3 9 3s9-1 9-3" "#fef3c7" "#450a0a" 1.0
    , mk "M5 12v.01M9 14v.01M15 14v.01M19 12v.01M12 15v.01" "" "#fcd34d" 2.0
    , mk "M21 2l-6 6M3 2l6 6" "" "#92400e" 1.0
    ]
  , Tuple "mtom"
    [mk "M4 9v8a8 3 0 0 0 16 0V9" "#3b82f6" "#1e3a8a" 1.0
    , mk "M4 9a8 3 0 1 0 16 0a8 3 0 1 0-16 0" "#dbeafe" "#1e3a8a" 1.0
    , mk "M18 2v5M18 2a2 1.4 0 1 0 3 1" "" "#1f2933" 1.2
    ]
  , Tuple "syndrum"
    [mk "M12 2l8.5 5v10L12 22l-8.5-5V7z" "#312e81" "#1e1b4b" 1.0
    , mk "M7 12a5 5 0 1 0 10 0a5 5 0 1 0 -10 0" "#6366f1" "#a5b4fc" 0.8
    , mk "M10.2 12a1.8 1.8 0 1 0 3.6 0a1.8 1.8 0 1 0 -3.6 0" "#e0e7ff" "" 1.0
    , mk "M12 12l5-3" "" "#f9a8d4" 0.8
    ]
  , Tuple "revcym"
    [mk "M2 14a10 2.5 0 1 0 20 0a10 2.5 0 1 0-20 0" "#fcd34d" "#92400e" 1.0
    , mk "M12 11.5V4" "" "#475569" 1.0
    , mk "M13 11h8M15.5 8l-2.5 3 2.5 3" "" "#ef4444" 1.3
    ]
  , Tuple "fret"
    [mk "M2 6h20v6H2z" "#92400e" "#451a03" 0.9
    , mk "M6 6v6M10 6v6M14 6v6M18 6v6" "" "#e5e7eb" 0.8
    , mk "M2 9h20" "" "#fde68a" 0.5
    , mk "M3 17l2-3 2 5 2-5 2 5 2-5 2 5 2-5 2 3" "" "#ef4444" 1.2
    ]
  , Tuple "breath"
    [mk "M3 8c0-3 2-4 4-4h2c2 0 3 1 3 3v6c0 1-1 2-2 2H7c-2 0-4-2-4-4z" "#fde68a" "#92400e" 0.9
    , mk "M13 9c3 0 4-1 7-1M13 12h8M13 15c3 0 4 1 7 1" "" "#38bdf8" 1.3
    ]
  , Tuple "sea"
    [mk "M14 7a3 3 0 1 0 6 0a3 3 0 1 0 -6 0" "#fde047" "#f59e0b" 0.9
    , mk "M2 14c2-3 4-3 5.5 0s4 3 5.5 0 4-3 5.5 0 3 2 3.5 1" "" "#0ea5e9" 1.4
    , mk "M2 19c2-3 4-3 5.5 0s4 3 5.5 0 4-3 5.5 0 3 2 3.5 1" "" "#38bdf8" 1.4
    ]
  , Tuple "bird"
    [mk "M3 14c0-5 4-8 9-8 2 0 3 1 4 2l5 1-4 2c0 4-3 8-8 8-4 0-6-2-6-5z" "#38bdf8" "#075985" 1.0
    , mk "M13.6 9a0.9 0.9 0 1 0 1.8 0a0.9 0.9 0 1 0 -1.8 0" "#0f172a" "" 1.0
    , mk "M16 8l5 1-5 1" "#f59e0b" "#b45309" 0.7
    , mk "M8 22l1-3M12 22l1-3" "" "#b45309" 1.0
    ]
  , Tuple "phone"
    [ mk "M4.5 14c1-3 4-4.5 7.5-4.5s6.500 1.5 7.500 4.5" "" "#7f1d1d" 2.6
    , mk "M4.5 14c1-3 4-4.5 7.5-4.5s6.500 1.5 7.500 4.5" "" "#ef4444" 1.7
    , mk "M2.5 12.5h5.5v7H2.5z M16 12.5h5.5v7H16z" "#b91c1c" "#7f1d1d" 1.0
    , mk "M8 5.2c2.6-1.4 5.4-1.4 8 0" "" "#f59e0b" 1.2
    , mk "M5.5 3c4-2.2 9-2.2 13 0" "" "#f59e0b" 1.2
    ]
  , Tuple "heli"
    [mk "M2 5h20" "" "#475569" 1.4
    , mk "M12 5v3" "" "#475569" 1.0
    , mk "M6 13c0-3 3-5 6-5s5 2 5 5-2 4-5 4H8z" "#22c55e" "#14532d" 1.0
    , mk "M17 12l5-2v4l-5-1" "#16a34a" "#14532d" 0.8
    , mk "M7 20h10M9 17v3M15 17v3" "" "#475569" 1.0
    ]
  , Tuple "applause"
    [ mk "M8 12L10.5 3" "" "#92400e" 2.6
    , mk "M6.2 12.5L7 4.5" "" "#92400e" 2.6
    , mk "M4.6 14L3.8 7" "" "#92400e" 2.6
    , mk "M10 12.8L13.6 5.8" "" "#92400e" 2.6
    , mk "M8 12L10.5 3" "" "#fcd34d" 1.5
    , mk "M6.2 12.5L7 4.5" "" "#fcd34d" 1.5
    , mk "M4.6 14L3.8 7" "" "#fcd34d" 1.5
    , mk "M10 12.8L13.6 5.8" "" "#fcd34d" 1.5
    , mk "M3.5 16a4.5 4.5 0 1 0 9 0a4.5 4.5 0 1 0-9 0" "#fcd34d" "#92400e" 1.0
    , mk "M16 12L13.5 3" "" "#92400e" 2.6
    , mk "M17.8 12.5L17 4.5" "" "#92400e" 2.6
    , mk "M19.4 14L20.2 7" "" "#92400e" 2.6
    , mk "M14 12.8L10.4 5.8" "" "#92400e" 2.6
    , mk "M16 12L13.5 3" "" "#fcd34d" 1.5
    , mk "M17.8 12.5L17 4.5" "" "#fcd34d" 1.5
    , mk "M19.4 14L20.2 7" "" "#fcd34d" 1.5
    , mk "M14 12.8L10.4 5.8" "" "#fcd34d" 1.5
    , mk "M11.5 16a4.5 4.5 0 1 0 9 0a4.5 4.5 0 1 0-9 0" "#fcd34d" "#92400e" 1.0
    , mk "M12 0.5v2M6 1.5l1.2 1.6M18 1.5l-1.2 1.6M2 5l1.7 1M22 5l-1.7 1" "" "#ef4444" 1.1
    ]
  , Tuple "gun"
    [mk "M2 7h16l3 1v4H12l-1 6H7l1-6H2z" "#6b7280" "#111827" 1.0
    , mk "M2 7v5" "" "#111827" 0.8
    , mk "M13 12l-1 5" "" "#111827" 1.0
    , mk "M21 6l2-2M22 9h2M21 11l2 2" "" "#f59e0b" 1.0
    ]
  , Tuple "d_bd"
    [mk "M5 6a7 4 0 0 1 14 0v12a7 4 0 0 1-14 0z" "#ef4444" "#7f1d1d" 1.0
    , mk "M5 6a7 4 0 1 0 14 0a7 4 0 1 0-14 0" "#fef3c7" "#7f1d1d" 1.0
    , mk "M10.5 6a1.5 1.5 0 1 0 3.0 0a1.5 1.5 0 1 0 -3.0 0" "#7f1d1d" "" 1.0
    , mk "M3 21l3-3M21 21l-3-3" "" "#475569" 1.2
    ]
  , Tuple "d_sn"
    [mk "M3 11v6a9 3 0 0 0 18 0v-6" "#cbd5e1" "#334155" 1.0
    , mk "M3 11a9 3 0 1 0 18 0a9 3 0 1 0-18 0" "#fff" "#334155" 1.0
    , mk "M3 15l18 0" "" "#64748b" 0.8
    , mk "M14 2l-5 7M20 3l-6 6" "" "#92400e" 1.1
    ]
  , Tuple "d_chh"
    [mk "M3 11a9 2.4 0 1 0 18 0a9 2.4 0 1 0-18 0" "#fcd34d" "#92400e" 1.0
    , mk "M3 14a9 2.4 0 1 0 18 0a9 2.4 0 1 0-18 0" "#fbbf24" "#92400e" 1.0
    , mk "M12 3v7M12 16v6" "" "#475569" 1.0
    ]
  , Tuple "d_ohh"
    [mk "M3 7a9 2.4 0 1 0 18 0a9 2.4 0 1 0-18 0" "#fcd34d" "#92400e" 1.0
    , mk "M3 15a9 2.4 0 1 0 18 0a9 2.4 0 1 0-18 0" "#fbbf24" "#92400e" 1.0
    , mk "M12 2v5M12 17v5" "" "#475569" 1.0
    , mk "M7 11l1-2M12 11v-2M17 11l-1-2" "" "#92400e" 0.9
    ]
  , Tuple "d_crash"
    [mk "M2 12L12 8l10 4-10 3z" "#fde047" "#92400e" 1.0
    , mk "M10.8 11.5a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0 -2.4 0" "#92400e" "" 1.0
    , mk "M12 14v8" "" "#475569" 1.1
    , mk "M5 6l2 3M19 6l-2 3M12 3v3" "" "#f59e0b" 1.0
    ]
  , Tuple "d_ride"
    [mk "M2 13a10 2.8 0 1 0 20 0a10 2.8 0 1 0-20 0" "#fcd34d" "#92400e" 1.0
    , mk "M10 13a2 2 0 1 0 4 0a2 2 0 1 0 -4 0" "#f59e0b" "#92400e" 0.8
    , mk "M12 15.5V22" "" "#475569" 1.1
    , mk "M6 12.2l.01 0M18 12.2l.01 0" "" "#92400e" 1.8
    ]
  , Tuple "d_ht"
    [mk "M7 8v9a5 3 0 0 0 10 0v-9" "#38bdf8" "#075985" 1.0
    , mk "M7 8a5 3 0 1 0 10 0a5 3 0 1 0 -10 0" "#e0f2fe" "#075985" 1.0
    , mk "M18 2l-4 4" "" "#92400e" 1.0
    ]
  , Tuple "d_mt"
    [mk "M6 8v9a6 3 0 0 0 12 0v-9" "#3b82f6" "#1e3a8a" 1.0
    , mk "M6 8a6 3 0 1 0 12 0a6 3 0 1 0 -12 0" "#e0f2fe" "#1e3a8a" 1.0
    , mk "M20 2l-4 4" "" "#92400e" 1.0
    ]
  , Tuple "d_lt"
    [mk "M5 9v9a7 3 0 0 0 14 0v-9" "#4f46e5" "#1e1b4b" 1.0
    , mk "M5 9a7 3 0 1 0 14 0a7 3 0 1 0 -14 0" "#e0f2fe" "#1e1b4b" 1.0
    , mk "M20 2l-4 5" "" "#92400e" 1.0
    ]
  , Tuple "d_clap"
    [mk "M4 14l4-9 3 1-2 5" "#fcd34d" "#92400e" 1.0
    , mk "M20 14l-4-9-3 1 2 5" "#fbbf24" "#92400e" 1.0
    , mk "M7 14c0 5 3 7 5 7s5-2 5-7l-2-4h-6z" "#fde68a" "#92400e" 1.0
    , mk "M3 3l2 2M21 3l-2 2M12 1v3" "" "#ef4444" 1.1
    ]
  , Tuple "d_rim"
    [mk "M3 13v5a9 3 0 0 0 18 0v-5" "#cbd5e1" "#334155" 1.0
    , mk "M3 13a9 3 0 1 0 18 0a9 3 0 1 0-18 0" "#fff" "#334155" 1.0
    , mk "M3 13h18" "" "#ef4444" 1.6
    , mk "M5 3l8 8" "" "#92400e" 1.2
    , mk "M18 5l2-2 1 3" "" "#f59e0b" 1.0
    ]
  , Tuple "d_cow"
    [mk "M5 6h14l3 14H2z" "#a16207" "#451a03" 1.0
    , mk "M5 6h14v3H5z" "#ca8a04" "#451a03" 0.9
    , mk "M8 13h8" "" "#fde68a" 0.8
    , mk "M9 3h6" "" "#451a03" 1.2
    ]
  , Tuple "d_ft"
    [mk "M5 8v9a7 3 0 0 0 14 0v-9" "#14b8a6" "#134e4a" 1.0
    , mk "M5 8a7 3 0 1 0 14 0a7 3 0 1 0 -14 0" "#e0f2fe" "#134e4a" 1.0
    , mk "M5 17v5M19 17v5" "" "#475569" 1.2
    ]
  , Tuple "d_hc"
    [mk "M7 3h10c0 4-1 9-2 17H9C8 12 7 7 7 3z" "#d97706" "#78350f" 1.0
    , mk "M7 3a5 1.4 0 1 0 10 0a5 1.4 0 1 0-10 0" "#fef3c7" "#78350f" 0.9
    , mk "M8 9h8M8.6 15h6.8" "" "#78350f" 0.9
    ]
  , Tuple "d_lc"
    [mk "M5.5 3h13c0 4-1.5 11-2.5 17H8C7 14 5.5 7 5.5 3z" "#92400e" "#451a03" 1.0
    , mk "M5.5 3a6.5 1.6 0 1 0 13 0a6.5 1.6 0 1 0-13 0" "#fef3c7" "#451a03" 0.9
    , mk "M7 9h10M7.7 15h8.6" "" "#fcd34d" 0.9
    ]
  , Tuple "d_tamb"
    [mk "M3 12a9 9 0 1 0 18 0a9 9 0 1 0 -18 0" "#fcd34d" "#92400e" 1.0
    , mk "M6.5 12a5.5 5.5 0 1 0 11.0 0a5.5 5.5 0 1 0 -11.0 0" "#fff7ed" "#92400e" 0.8
    , mk "M12 3v1.5M12 19.5V21M3 12h1.5M19.5 12H21" "" "#475569" 1.6
    , mk "M5.5 6.5a1 1 0 1 0 2 0a1 1 0 1 0 -2 0" "#9ca3af" "" 1.0
    , mk "M16.5 17.5a1 1 0 1 0 2 0a1 1 0 1 0 -2 0" "#9ca3af" "" 1.0
    ]
  , Tuple "d_shaker"
    [mk "M8 5l8 14-3 2-8-14z" "#f97316" "#7c2d12" 1.0
    , mk "M13 8l2 3M10.5 12l1.5 2.5" "" "#fff7ed" 0.9
    , mk "M6 3l3-1 2 3-3 1z" "#b45309" "#451a03" 0.9
    , mk "M19 6v.01M21 10v.01M17 3v.01" "" "#f59e0b" 2.0
    ]
  , Tuple "d_claves"
    [mk "M3 17l12-12 2 2L5 19z" "#d6a461" "#5b3a1a" 1.0
    , mk "M8 20L20 8l2 2-12 12z" "#c4903f" "#5b3a1a" 1.0
    , mk "M4 3l1 2M9 2v2M2 8l2 .5" "" "#f59e0b" 0.9
    ]
  ]

-- | アイコン名の一覧
iconNames :: Array String
iconNames = map fst icons

-- | 音色の系統 (patchFamilies の順) → アイコン
family :: Array String
family = [ "piano", "mallet", "organ", "guitar", "bass", "violin", "ensemble", "brass", "reed", "pipe"
  , "lead", "pad", "sparkle", "ethnic", "drum", "sfx", "bell", "square", "chip", "cloud" ]

-- | 名前がアイコンの中にあればそのまま、無ければ "piano"
keyOf :: String -> String
keyOf k = if A.elem k iconNames then k else "piano"

-- | GM 104〜127 (民族楽器・パーカッシブ・効果音) の 1 音色ごとの絵
gmKeys :: Array String
gmKeys =
  [ "sitar", "banjo", "shamisen", "koto", "kalimba", "bagpipe", "violin", "shanai"
  , "tinkle", "agogo", "steel", "woodblock", "taiko", "mtom", "syndrum", "revcym"
  , "fret", "breath", "sea", "bird", "phone", "heli", "applause", "gun" ]

-- | ドラム音色 (160〜) ごとの絵 (Presets の並び順)
drumKeys :: Array String
drumKeys =
  [ "d_bd", "d_sn", "d_chh", "d_ohh", "d_crash", "d_ride", "d_ht", "d_mt", "d_lt", "d_clap"
  , "d_rim", "d_cow", "d_ft", "d_hc", "d_lc", "d_tamb", "d_shaker", "d_claves" ]

-- | gmKeys の先頭の音色番号 (GM の民族楽器から)
gmKeysFirst :: Int
gmKeysFirst = 104

-- | GM のストリングス系 (48〜51) は、弦楽器の絵にする
stringsFirst :: Int
stringsFirst = 48

stringsLast :: Int
stringsLast = 51

-- | 音色番号から (ドラムは drumKeys、民族楽器から後の GM は 1 音色ごと、ほかは系統ごとの絵)
keyOfPatch :: Int -> String
keyOfPatch p
  | p >= drumFirst = fromMaybe "kit" (A.index drumKeys (p - drumFirst))
  | p >= gmKeysFirst && p < extFirst = fromMaybe "ethnic" (A.index gmKeys (p - gmKeysFirst))
  | p >= stringsFirst && p <= stringsLast = "violin"
  | otherwise = fromMaybe "piano" (A.index family (p / familySize))

-- | アイコン名の層 (無ければ空)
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
