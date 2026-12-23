-- | 音色バンクの保存形式 (JSON) の読み書き
-- |
-- | 書き出しは JSON.stringify と同じ形 (キーの並びも同じ) にする。
-- | 読み込みは寛容に: 数でないもの・無いものは NaN、am は -1 (無い) / 0 / 1 にして、範囲の検査は App.Bank で行う。
module BankJson
  ( LooseOp
  , LoosePatch
  , encodePatch
  , stringifyBank
  , parseBank
  , LibSong
  , parseLibrary
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as J
import Data.Argonaut.Parser (jsonParser)
import Data.Array as A
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as N
import Data.String as S
import Data.Tuple (Tuple(..))
import Foreign.Object as O
import Presets (Patch)
import Util (numStr, toN)

-- | 保存データから読んだオペレータ (数でないもの・無いものは NaN、am は -1 / 0 / 1)
type LooseOp =
  { ar :: Number, dr :: Number, sr :: Number, rr :: Number, sl :: Number, tl :: Number, ks :: Number, mul :: Number, dt :: Number, am :: Int, wave :: Number }

type LoosePatch =
  { name :: String, alg :: Number, fb :: Number, freq :: Number, pmd :: Number, amd :: Number, start :: Number, time :: Number
  , ops :: Array LooseOp, note :: Number, pan :: Number }

-- ------------------------------------------------------------------ 書き出し
obj :: Array (Tuple String Json) -> Json
obj = J.fromObject <<< O.fromFoldable

-- | 整数を JSON の数にする
int :: Int -> Json
int = J.fromNumber <<< toN

-- | 音色を保存用の JSON にする (note・pan はドラムだけ、gm は拡張音色だけ)
encodePatch :: Boolean -> Patch -> Json
encodePatch isDrum p = obj $
  [ Tuple "name" (J.fromString p.name)
  , Tuple "alg" (int p.alg)
  , Tuple "fb" (int p.fb)
  , Tuple "lfo" (obj [ Tuple "freq" (J.fromNumber p.lfo.freq), Tuple "pmd" (J.fromNumber p.lfo.pmd), Tuple "amd" (J.fromNumber p.lfo.amd) ])
  , Tuple "pitch" (obj [ Tuple "start" (J.fromNumber p.pitch.start), Tuple "time" (J.fromNumber p.pitch.time) ])
  , Tuple "ops" (J.fromArray (map op p.ops))
  ]
    <> (if isDrum then [ Tuple "note" (int p.note), Tuple "pan" (int p.pan) ] else [])
    <> (if p.gm >= 0 then [ Tuple "gm" (int p.gm) ] else [])
  where
  op q = obj
    [ Tuple "ar" (int q.ar), Tuple "dr" (int q.dr), Tuple "sl" (int q.sl), Tuple "sr" (int q.sr), Tuple "rr" (int q.rr)
    , Tuple "tl" (int q.tl), Tuple "ks" (int q.ks), Tuple "mul" (int q.mul), Tuple "dt" (int q.dt)
    , Tuple "am" (J.fromBoolean q.am), Tuple "wave" (int q.wave)
    ]

-- | 音色の配列を JSON の文字列にする (pretty なら 1 字下げで改行)
stringifyBank :: Boolean -> Array Json -> String
stringifyBank pretty ps = (if pretty then J.stringifyWithIndent 1 else J.stringify) (J.fromArray ps)

-- ------------------------------------------------------------------ 読み込み
-- | JSON の文字列 → 音色の配列 (配列でなければ Nothing、要素が null なら Nothing)
-- | songs/index.json: 外のファイルにある曲の一覧
type LibSong = { group :: String, name :: String, file :: String, reading :: String, composer :: String }

-- | songs/index.json (曲の一覧) を読む。形が違う要素は飛ばし、無い項目は既定値 (読み = 空、作曲者 = その他)
parseLibrary :: String -> Array LibSong
parseLibrary s = case jsonParser s >>= \j -> maybe (Left "") Right (J.toArray j) of
  Right arr -> A.mapMaybe one arr
  Left _ -> []
  where
  one j = do
    o <- J.toObject j
    let str k = O.lookup k o >>= J.toString
    group <- str "group"
    name <- str "name"
    file <- str "file"
    pure { group, name, file, reading: fromMaybe "" (str "reading"), composer: fromMaybe "その他" (str "composer") }

-- | 音色バンクの JSON を読む。null の要素は Nothing。各音色は型が不確かでも読めるようにゆるく読む
parseBank :: String -> Maybe (Array (Maybe LoosePatch))
parseBank s = do
  json <- hush (jsonParser s)
  arr <- J.toArray json
  pure (map (\p -> if J.isNull p then Nothing else Just (loosePatch p)) arr)

-- | 数として読める値 (JS の +v と同じく真偽値・数字の文字列も数とみなす)。読めなければ NaN
num :: Maybe Json -> Number
num = maybe N.nan \v ->
  J.caseJson (const N.nan)
    (\b -> if b then 1.0 else 0.0)
    (\x -> x)
    (\s -> if s == "" then N.nan else if S.trim s == "" then 0.0 else fromMaybe N.nan (N.fromString (S.trim s) >>= finiteOnly))
    (const N.nan)
    (const N.nan)
    v
  where
  finiteOnly x = if N.isFinite x then Just x else Nothing

-- | JS の真偽 (false・0・NaN・空文字・null は偽)
truthy :: Json -> Boolean
truthy = J.caseJson (const false) identity (\x -> x /= 0.0 && not (N.isNaN x)) (_ /= "") (const true) (const true)

-- | オブジェクトの項目 (オブジェクトが無ければ Nothing)
field :: String -> Maybe (O.Object Json) -> Maybe Json
field k o = o >>= O.lookup k

-- | JSON の音色を、欠けた項目・型の違う項目があっても読んで LoosePatch にする (後で sanitize が範囲内に直す)
loosePatch :: Json -> LoosePatch
loosePatch json =
  let
    p = J.toObject json
    lfo = field "lfo" p >>= J.toObject
    pitch = field "pitch" p >>= J.toObject
    ops = fromMaybe [] (field "ops" p >>= J.toArray)
    opOf i =
      let
        s = A.index ops i >>= \o -> if truthy o then J.toObject o else Nothing
        f k = num (field k s)
      in
        { ar: f "ar", dr: f "dr", sr: f "sr", rr: f "rr", sl: f "sl", tl: f "tl", ks: f "ks", mul: f "mul", dt: f "dt"
        , am: case field "am" s of
            Nothing -> -1
            Just a | J.isNull a -> -1
            Just a -> if truthy a then 1 else 0
        , wave: f "wave"
        }
  in
    { name: maybe "" nameOf (field "name" p)
    , alg: num (field "alg" p)
    , fb: num (field "fb" p)
    , freq: num (field "freq" lfo)
    , pmd: num (field "pmd" lfo)
    , amd: num (field "amd" lfo)
    , start: num (field "start" pitch)
    , time: num (field "time" pitch)
    , ops: map opOf (A.range 0 3)
    , note: num (field "note" p)
    , pan: num (field "pan" p)
    }
  where
  -- JS の p.name ? String(p.name) : ''
  nameOf v =
    if not (truthy v) then ""
    else J.caseJson (const "") (\b -> if b then "true" else "false") numStr identity (const "") (const "[object Object]") v
