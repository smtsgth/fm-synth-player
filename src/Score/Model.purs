-- | 楽譜モデルと MML ⇄ 楽譜の相互変換
-- |
-- |   Score = { meter, key, tempos: [{tick, bpm}], endTick, parts }
-- |   Part  = { name, rhythm, patch, vol, pan, q, clef, notes }   (notes は tick 順)
-- |   SNote = メロディ: note (drum = -1)。同じ tick の音は和音 (長さをそろえる)
-- |           リズム : drum (note = -1)
-- |   vol / patch / pan / q はパートの既定値と違うときだけ持つ (持たないときは -1)。
-- |   id は編集中に音符を見分けるための番号 (楽譜の中で重ならない)。
module Score.Model
  ( SNote
  , Part
  , Score
  , Meter
  , Spelled
  , noteMin
  , noteMax
  , defaultMeter
  , meterDens
  , maxMeterNum
  , maxKeyAccs
  , emptyScore
  , newPart
  , barTicksOf
  , keyAccs
  , spell
  , naturalPC
  , keyName
  , detectKey
  , meterOf
  , keyOf
  , importMML
  , exportMML
  , sortNotes
  , notesEnd
  , resolveOverlaps
  , clearRange
  , renumber
  , maxId
  , tempoSegs
  , tickToSec
  , secToTick
  , mkNote
  , lenTokens
  , fmtQ
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (foldl, maximum, sum)
import Data.Int as Int
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number as N
import Data.Set as Set
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (match) as Re
import Data.String.Regex.Flags (multiline) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Data.Array.NonEmpty as NEA
import Data.Tuple (Tuple(..), fst, snd)
import Mml as Mml
import Presets (centerPan, middleC)
import Util (clampI, clampN, divF, modP, sortWithImpl, toN, truncI)
import UiText as Txt

type SNote =
  { id :: Int
  , tick :: Number
  , len :: Number
  , note :: Int
  , drum :: Int
  , vol :: Int
  , patch :: Int
  , pan :: Int
  , modDepth :: Int
  , q :: Number
  , slur :: Boolean
  }

type Part =
  { name :: String
  , rhythm :: Boolean
  , patch :: Int
  , vol :: Int
  , pan :: Int
  , modDepth :: Int
  , q :: Number
  , clef :: String
  , notes :: Array SNote
  }

type Meter = { num :: Int, den :: Int }

type Score =
  { meter :: Meter
  , key :: Maybe Int
  , tempos :: Array Mml.Tempo
  , endTick :: Number
  , parts :: Array Part
  }

-- | MML で書ける範囲 (o0 c 〜 o8 b)。楽譜エディタで置ける音の範囲
noteMin :: Int
noteMin = Mml.noteOfC 0

noteMax :: Int
noteMax = Mml.noteOfC Mml.maxOctave + 11

-- | 拍子の指定がないときの 4/4
defaultMeter :: Meter
defaultMeter = { num: 4, den: 4 }

-- | 拍子の分母に書ける値と、分子の上限
meterDens :: Array Int
meterDens = [ 1, 2, 4, 8, 16 ]

maxMeterNum :: Int
maxMeterNum = 32

-- | 調号の ♯・♭ の数の上限 (調号は -maxKeyAccs〜maxKeyAccs)
maxKeyAccs :: Int
maxKeyAccs = 7

-- | 空の楽譜と、音のない MML を読み込んだときの小節数
defaultBars :: Number
defaultBars = 8.0

-- | MML に書き出すとき、この小節数ごとに改行する
barsPerLine :: Int
barsPerLine = 4

-- | 1 つの記号で書けない長さは、この数までの記号に分けてタイでつなぐ (それでも書けなければ %ティック数)
maxTiedParts :: Int
maxTiedParts = 3

-- | 全音符の長さ (ティック)。MML と同じ
whole :: Number
whole = Mml.whole

-- | 音符を作る (開始・長さ・音高・ドラム番号。音高かドラムのどちらかは使わず -1 にする)。
-- | vol・patch・pan・modDepth・q が -1 なのは「パートの設定に従う」の意味。id は後で renumber / newId が振る
mkNote :: Number -> Number -> Int -> Int -> SNote
mkNote tick len note drum = { id: 0, tick, len, note, drum, vol: -1, patch: -1, pan: -1, modDepth: -1, q: -1.0, slur: false }

-- | パートを作る (名前・リズムか・音色)。音量・定位・ゲートは既定値、音部記号は自動 (clef = "auto")
newPart :: String -> Boolean -> Int -> Part
newPart name rhythm patch = { name, rhythm, patch, vol: Mml.defaultVol, pan: centerPan, modDepth: 0, q: Mml.defaultQ, clef: "auto", notes: [] }

-- | 空の楽譜 (4/4、ハ長調、既定のテンポ、defaultBars 小節、パート A だけ)
emptyScore :: Score
emptyScore =
  { meter: defaultMeter, key: Just 0, tempos: [ { tick: 0.0, bpm: Mml.defaultBpm } ], endTick: whole * defaultBars
  , parts: [ newPart "A" false 0 ]
  }

-- | 1 小節の長さ (ティック)。拍子 num/den から (4/4 なら全音符 = 192)
barTicksOf :: Meter -> Number
barTicksOf m = N.round ((whole * toN m.num) / toN m.den)

-- ---------------------------------------------------------------- 調号と音名の綴り
-- | 半音の位置 (0〜11、C = 0) → 音名の番号 (C D E F G A B = 0〜6)。黒鍵は ♯ で綴る (C♯ → C)
letterOfPC :: Array Int
letterOfPC = [ 0, 0, 1, 1, 2, 3, 3, 4, 4, 5, 5, 6 ]

-- | 半音の位置 → ♯ の有無 (黒鍵が 1)
accOfPC :: Array Int
accOfPC = [ 0, 1, 0, 1, 0, 0, 1, 0, 1, 0, 1, 0 ]

-- | 音名の番号 (C D E F G A B) → 半音の位置 (0 2 4 5 7 9 11)
naturalPC :: Array Int
naturalPC = [ 0, 2, 4, 5, 7, 9, 11 ]

-- | 配列の i 番目 (範囲外は 0)
ix :: Array Int -> Int -> Int
ix xs i = fromMaybe 0 (A.index xs i)

-- | F C G D A E B (C = 0 … B = 6)
sharpOrder :: Array Int
sharpOrder = [ 3, 0, 4, 1, 5, 2, 6 ]

-- | B E A D G C F
flatOrder :: Array Int
flatOrder = [ 6, 2, 5, 1, 4, 0, 3 ]

-- | 調号 k での各音名 (C〜B) の変化 (+1 / -1 / 0)
keyAccs :: Int -> Array Int
keyAccs k =
  A.range 0 6 <#> \l ->
    if k > 0 && A.elem l (A.take k sharpOrder) then 1
    else if k < 0 && A.elem l (A.take (-k) flatOrder) then -1
    else 0

-- | 変化記号の付かない音 (白鍵) のノート番号 → 全音階番号 (1 オクターブに 7 つ。五線上の位置の基準)
diatonicNat :: Int -> Int
diatonicNat nat = (divF nat 12 - 1) * 7 + ix letterOfPC (modP nat 12)

type Spelled = { d :: Int, acc :: Int }

-- | MIDI ノート番号を調号に合わせて綴る → { d: 全音階番号 (オクターブ×7 + 音名), acc: -1 / 0 / +1 }
spell :: Int -> Int -> Spelled
spell midi k =
  let
    ka = keyAccs k
    pc = modP midi 12
  in
    case A.find (\l -> modP (ix naturalPC l + ix ka l + 12) 12 == pc) (A.range 0 6) of
      Just l -> { d: diatonicNat (midi - ix ka l), acc: ix ka l }
      Nothing
        | ix accOfPC pc == 0 -> { d: diatonicNat midi, acc: 0 }
        | k >= 0 -> { d: diatonicNat (midi - 1), acc: 1 }
        | otherwise -> { d: diatonicNat (midi + 1), acc: -1 }

-- | 調号 k (♯ の数、♭ は負) → 調の名前 "ハ長調 / イ短調" の形 (日本語)
keyName :: Int -> String
keyName k = fromMaybe "" (A.index Txt.names.keysJa (k + 7))

-- | 音符の高さから調を推定する (音階から外れる音が一番少ない調。同じなら調号の少ない方)
detectKey :: Array Part -> Int
detectKey parts =
  let
    w = foldl (\acc n -> fromMaybe acc (A.modifyAt (modP n.note 12) (_ + n.len) acc)) (A.replicate 12 0.0)
      (A.concatMap (\p -> if p.rhythm then [] else p.notes) parts)
    total = sum w
    pick st k =
      let
        ka = keyAccs k
        inScale = map (\l -> modP (ix naturalPC l + ix ka l + 12) 12) (A.range 0 6)
        out = sum (A.mapWithIndex (\pc x -> if A.elem pc inScale then 0.0 else x) w)
      in
        if out < st.bestOut - total * 0.01 then { best: k, bestOut: out } else st
  in
    if total == 0.0 then 0
    else (foldl pick { best: 0, bestOut: N.infinity } [ 0, 1, -1, 2, -2, 3, -3, 4, -4, 5, -5, 6, -6 ]).best

-- | ティック順 (同じなら音の高さ・ドラムの番号順)
sortNotes :: Part -> Part
sortNotes p = p { notes = sortWithImpl cmp p.notes }
  where
  cmp a b = if a.tick /= b.tick then a.tick - b.tick else toN (val a - val b)
  val n = if n.drum >= 0 then n.drum else n.note

-- | 全パートの音符のうち、一番最後に終わる時刻 (ティック)
notesEnd :: Array Part -> Number
notesEnd parts = foldl (\m p -> foldl (\mm n -> max mm (n.tick + n.len)) m p.notes) 0.0 parts

-- | 音符に通し番号を振り直す
renumber :: Score -> Score
renumber s =
  let
    step acc p =
      let ns = A.mapWithIndex (\i n -> n { id = acc.next + i }) p.notes
      in { next: acc.next + A.length ns, parts: A.snoc acc.parts (p { notes = ns }) }
    r = foldl step { next: 1, parts: [] } s.parts
  in
    s { parts = r.parts }

-- | 楽譜の中で一番大きい音符の id (新しい id を振るときの基準)
maxId :: Score -> Int
maxId s = fromMaybe 0 (maximum (A.concatMap (\p -> map _.id p.notes) s.parts))

-- ---------------------------------------------------------------- MML → 楽譜
gateToQ :: Mml.Note -> Number
gateToQ n
  | n.len <= 0.0 = Mml.defaultQ
  | n.gate <= 1.0 && n.len > 1.0 = Mml.minQ
  | otherwise = clampN Mml.minQ Mml.qDivisions (N.round ((n.gate * Mml.qDivisions / n.len) * 100.0) / 100.0)

-- | MML の #meter 行から拍子を読む (分母は meterDens、分子は 1〜maxMeterNum。読めなければ Nothing)
meterOf :: String -> Maybe Meter
meterOf text = case Re.match (Re.unsafeRegex "^\\s*#meter\\s+(\\d+)\\s*\\/\\s*(\\d+)" Re.multiline) text of
  Just m -> do
    n <- join (NEA.index m 1) >>= Int.fromString
    d <- join (NEA.index m 2) >>= Int.fromString
    if A.elem d meterDens then Just { num: clampI 1 maxMeterNum n, den: d } else Nothing
  Nothing -> Nothing

-- | MML の #key 行から調号 (♯ の数。♭ は負) を読む
keyOf :: String -> Maybe Int
keyOf text = case Re.match (Re.unsafeRegex "^\\s*#key\\s+([+-]?\\d+)" Re.multiline) text of
  Just m -> clampI (-maxKeyAccs) maxKeyAccs <$> (join (NEA.index m 1) >>= \s -> Int.fromString (if S.take 1 s == "+" then S.drop 1 s else s))
  Nothing -> Nothing

-- | "#clef A bass" の行 (パート名と音部記号 treble / bass) を読む
clefsOf :: String -> Array (Tuple String String)
clefsOf text = A.mapMaybe one (S.split (S.Pattern "\n") text)
  where
  one line =
    let ws = A.filter (_ /= "") (S.split (S.Pattern " ") (S.trim line))
    in case ws of
      [ "#clef", nm, c ] | c == "treble" || c == "bass" -> Just (Tuple nm c)
      _ -> Nothing

-- | MML のトラック 1 つ → パート。音量・音色・定位・ゲートは、最初の音の値をパートの設定にして、
-- | 違う音にだけ値を持たせる (持たないときは -1)
partOf :: Mml.Track -> Part
partOf t =
  let
    p0 = newPart t.name t.rhythm 0
    p = case A.head t.notes of
      Nothing -> p0
      Just f ->
        if t.rhythm then p0 { vol = f.vol }
        else p0
          { vol = f.vol
          , patch = f.patch
          , pan = f.pan
          , modDepth = f.modDepth
          , q = maybe p0.q gateToQ (A.find (not <<< _.legato) t.notes)
          }
    conv n =
      if t.rhythm then (mkNote n.tick n.len (-1) n.drum) { vol = if n.vol /= p.vol then n.vol else -1 }
      else
        let
          q = gateToQ n
        in
          (mkNote n.tick n.len n.note (-1))
            { vol = if n.vol /= p.vol then n.vol else -1
            , patch = if n.patch /= p.patch then n.patch else -1
            , pan = if n.pan /= p.pan then n.pan else -1
            , modDepth = if n.modDepth /= p.modDepth then n.modDepth else -1
            , slur = n.legato
            , q = if not n.legato && q /= p.q then q else -1.0
            }
  in
    sortNotes (p { notes = map conv t.notes })

-- | MML のテキスト → 楽譜。Mml.compile の結果 (音符・休符・テンポなど) を、楽譜エディタが扱うパートと音符に直す。
-- | #meter・#key・#clef の指定、音量・音色・定位・ゲートの変化も、パートまたは音符ごとの設定として取り込む
importMML :: String -> { score :: Score, errors :: Array String }
importMML text =
  let
    res = Mml.compile text
    meter = fromMaybe defaultMeter (meterOf text)
    clefs = clefsOf text
    withClef p = case A.find (\t -> fst t == p.name) clefs of
      Just t | not p.rhythm -> p { clef = snd t }
      _ -> p
    parts0 = map (withClef <<< partOf) res.tracks
    parts = if A.null parts0 then [ newPart "A" false 0 ] else parts0
    endTick = if res.endTick == 0.0 then barTicksOf meter * defaultBars else res.endTick
    key = case keyOf text of
      Just k -> k
      Nothing -> detectKey parts
  in
    { score: renumber
        { meter
        , key: Just key
        , tempos: if A.null res.tempos then [ { tick: 0.0, bpm: Mml.defaultBpm } ] else res.tempos
        , endTick
        , parts
        }
    , errors: res.errors
    }

-- ---------------------------------------------------------------- 楽譜 → MML
-- | 1 つの音長を表す MML の書き方 (4, 8., 12 など)。登録順を保つ
lenTokens :: Array (Tuple Number String)
lenTokens =
  let
    base = A.concatMap
      ( \n ->
          let t = whole / toN n
          in [ Tuple t (show n) ] <> (if n <= 32 then [ Tuple (t * 1.5) (show n <> ".") ] else []) <> (if n <= 16 then [ Tuple (t * 1.75) (show n <> "..") ] else [])
      )
      Mml.noteValues
    uniq = foldl (\acc x -> if isJust (lookupTok (fst x) acc) then acc else A.snoc acc x) [] base
  in
    -- 3 連符の長さ (3, 6, …, 96 分 = 2 分〜64 分の 3 連符)
    foldl (\acc n -> let t = whole / toN n in if isJust (lookupTok t acc) then acc else A.snoc acc (Tuple t (show n))) uniq (map (\v -> v * 3 / 2) (A.drop 1 Mml.noteValues))

-- | 長さ (ティック) → MML の長さの書き方 (4, 8. など) を表から探す
lookupTok :: Number -> Array (Tuple Number String) -> Maybe String
lookupTok t xs = snd <$> A.find (\x -> fst x == t) xs

-- | 長さ (ティック) を 1 つの MML の長さ記号で書けるなら、その書き方
tokOf :: Number -> Maybe String
tokOf t = lookupTok t lenTokens

-- | 1 つの記号で書ける整数の長さを、長い順に並べたもの (長さを分割するとき、長い方から切り出す)
greedy :: Array Number
greedy = A.reverse (A.sort (A.filter (\t -> t == N.floor t) (map fst lenTokens)))

-- | 長さを MML の長さ記号の並びにする。1 つで書けなければ長い方から最大 maxTiedParts 個に分け (タイでつなぐ)、
-- | それでも書けなければ %ティック数 の形にする
lenParts :: Number -> Array String
lenParts ticks = case tokOf ticks of
  Just s -> [ s ]
  Nothing ->
    let
      go rem out
        | rem > 0.0 && A.length out <= maxTiedParts = case A.find (_ <= rem) greedy of
            Just t -> go (rem - t) (A.snoc out (fromMaybe "" (tokOf t)))
            Nothing -> { rem, out }
        | otherwise = { rem, out }
      r = go ticks []
    in
      if r.rem > 0.0 || A.length r.out > maxTiedParts then [ "%" <> fmtTick ticks ] else r.out

-- | ティック数を文字にする (整数なら小数点なし)
fmtTick :: Number -> String
fmtTick t = if t == N.floor t then show (truncI t) else show t

-- | q やテンポの書き方 (小数 2 桁まで)
fmtQ :: Number -> String
fmtQ v =
  let r = N.round (v * 100.0) / 100.0
  in if r == N.floor r then show (truncI r) else show r

-- | パートの中で一番よく使われている音の長さ (MML の L 指定にして、各音符の長さ記号を省略するため)
mostCommonLen :: Part -> Number
mostCommonLen p =
  let
    cnt = map _.len (A.filter (isJust <<< tokOf <<< _.len) p.notes)
    counted = foldl (\acc l -> case A.findIndex (\x -> fst x == l) acc of
        Just i -> fromMaybe acc (A.modifyAt i (\(Tuple a c) -> Tuple a (c + 1)) acc)
        Nothing -> A.snoc acc (Tuple l 1)) [] cnt
  in
    fst (foldl (\best x -> if snd x > snd best then x else best) (Tuple (toN Mml.tpq) 0) counted)

-- | 音名の文字 (番号 0〜6 → c d e f g a b)
lettersS :: String
lettersS = "cdefgab"

-- | 楽譜 → MML テキスト。ヘッダ (#meter・#key・#clef・テンポ) とパートごとの本文を出す。
-- | 和音・休符・タイ・ゲート・音量・音色・定位の変化を必要なときだけ書き、同じ時刻の音は和音にまとめる。title は先頭のコメントに入れる。
-- | 調号が未設定なら音から推定する。テンポ変更は音の途中に書けないので、その時刻に音が鳴っていないパートの切れ目に置く。
-- | 本文は barsPerLine 小節ごとに改行し、先頭のパートには曲の終わりの位置を渡す (emitPart が使う)。
-- |
-- | パートごとに emitPart で語 (@0、c4、r8、| など) の列を作り、下の partLines で行に組み立てる
exportMML :: Score -> String -> String
exportMML s title =
  let
    bar = barTicksOf s.meter
    key = fromMaybe (detectKey s.parts) s.key
    header =
      [ "#meter " <> show s.meter.num <> "/" <> show s.meter.den
      , "#key " <> show key <> "   ; " <> keyName key
      ] <> A.mapMaybe (\p -> if p.clef == "treble" || p.clef == "bass" then Just ("#clef " <> p.name <> " " <> p.clef) else Nothing) (A.filter (not <<< _.rhythm) s.parts)
      <>
      [ "; " <> (if title == "" then Txt.score.mmlTitle else title)
      ]
    -- 曲の終わり (楽譜の長さと、はみ出した音の終わりの遅い方)
    end = foldl max s.endTick (map (\p -> foldl (\m n -> max m (n.tick + n.len)) 0.0 p.notes) s.parts)
    -- テンポ変更はどこかのパートの「音の切れ目」に書く必要があるので、置けるパートを選ぶ
    -- (その時刻に音が鳴っていない最初のパート。リズムは休符に分けて書けるのでいつでも置ける。
    --  どこにも置けなければ先頭のパートに書き、その音はそこで切る)
    sortedTempos = sortWithImpl (\a b -> a.tick - b.tick) s.tempos
    placeOf tp =
      if tp.tick > 0.0 then fromMaybe 0 (A.findIndex (\p -> p.rhythm || not (A.any (\n -> n.tick < tp.tick && n.tick + n.len > tp.tick) p.notes)) s.parts)
      else 0
    tempoAt pi = A.filter (\tp -> placeOf tp == pi) sortedTempos
    -- パート 1 つ分の行。行の頭はパート名 (3 文字幅にそろえる)
    partLines pi p =
      let
        tempos = tempoAt pi
        out = emitPart p bar (map _.tick tempos) tempos (if pi == 0 then end else 0.0) key
        prefix = padEnd 3 p.name
        -- barsPerLine 小節ごとに改行
        step st tok =
          if tok == "|" then
            let bars = st.bars + 1
            in
              if bars `mod` barsPerLine == 0 then st { bars = bars, lines = A.snoc st.lines (prefix <> S.trim st.line), line = "" }
              else st { bars = bars, line = st.line <> " | " }
          else st { line = st.line <> (if st.line /= "" && not (endsWithSpace st.line) then " " else "") <> tok }
        r = foldl step { bars: 0, lines: [], line: "" } out
      in
        r.lines <> (if S.trim r.line /= "" || A.null p.notes then [ prefix <> S.trim r.line ] else [])
  in
    S.joinWith "\n" (header <> A.concat (A.mapWithIndex partLines s.parts)) <> "\n"
  where
  endsWithSpace l = SCU.takeRight 1 l == " "
  padEnd n str = if S.length str >= n then str else padEnd n (str <> " ")

-- | パート 1 つを書き出すときの、途中で変わらない値
type EmitCtx =
  { part :: Part -- 書き出すパート
  , bar :: Number -- 1 小節の長さ
  , cutTicks :: Array Number -- ここでタイを切る位置 (このパートに書くテンポ変更の時刻)
  , tempos :: Array Mml.Tempo -- このパートに書くテンポ変更
  , key :: Int -- 調号 (音名の綴り方に使う)
  , defTok :: String -- l で指定する既定の音長
  }

-- | 書き出しの途中の状態。書き出しの関数は Emit を受け取り、語を足した新しい Emit を返す。
-- | out は新しい順 (末尾の語を直すことがあるので、逆順にためて最後に戻す)。
-- | 配列の末尾に 1 つずつ足すと、そのたびに全体を写すので長い曲でとても遅くなるため、リストの先頭に足す
type Emit =
  { out :: List String
  , tick :: Number -- ここまで書いた時刻
  , oct :: Maybe Int -- 今のオクターブ (まだ指定していなければ Nothing)
  , ti :: Int -- 次に書くテンポ変更の番号
  , patch :: Int -- 今の音色 (@)
  , vol :: Int -- 今の音量 (v)
  , pan :: Int -- 今の定位 (p)
  , modDepth :: Int -- 今のビブラートの深さ (m)
  , q :: Number -- 今のゲート (q)
  }

-- | パート 1 つ分のトークン列を作る (padTo0 まで休符で埋める)。
-- |   1. 時刻 0 のテンポがあれば書き、先頭の指定 (@ v p q l。リズムは v l だけ) を書く。
-- |      l には一番よく使う音長を指定して、同じ長さの音符は長さを省く
-- |   2. 同じ時刻の音をまとめ (groupsOf)、順に書く (rhythmGroup か melodyGroup)。間が空けば休符を入れる
-- |   3. 最後の音の後は padTo0 (と、書き残したテンポ変更の時刻) まで休符で埋め、残りのテンポを書く
emitPart :: Part -> Number -> Array Number -> Array Mml.Tempo -> Number -> Int -> Array String
emitPart p bar cutTicks tempos padTo0 key =
  let
    defTok = fromMaybe "4" (tokOf (mostCommonLen p))
    ctx = { part: p, bar, cutTicks, tempos, key, defTok }
    head =
      (if p.rhythm then [] else [ "@" <> show p.patch ])
        <> [ "v" <> show p.vol ]
        <> (if p.rhythm then [] else [ "p" <> show p.pan, "q" <> fmtQ p.q ])
        -- ビブラートは、使うパートだけ書く (MML の既定は 0)
        <> (if p.rhythm || p.modDepth == 0 then [] else [ "m" <> show p.modDepth ])
        <> [ "l" <> defTok ]
    st0 = pushTempoUpTo ctx 0.0 { out: Nil, tick: 0.0, oct: Nothing, ti: 0, patch: p.patch, vol: p.vol, pan: p.pan, modDepth: p.modDepth, q: p.q }
    st1 = foldl (flip push) st0 head
    groups = groupsOf p.notes
    nextOf i = A.index groups (i + 1)
    withNext = A.mapWithIndex (\i g -> { g, next: nextOf i }) groups
    st2 = foldl (if p.rhythm then rhythmGroup ctx else melodyGroup ctx) st1 withNext
    padTo = foldl max padTo0 (map _.tick tempos)
    st3 = if padTo > st2.tick then rest ctx st2.tick padTo st2 else st2
  in
    A.reverse (A.fromFoldable (pushTempoUpTo ctx N.infinity st3).out) -- 残りのテンポ変更を全部書く

-- | 語を 1 つ足す (リストの先頭 = 出力の末尾)
push :: String -> Emit -> Emit
push t st = st { out = t : st.out }

-- | 時刻 t までのテンポ変更を書く
pushTempoUpTo :: EmitCtx -> Number -> Emit -> Emit
pushTempoUpTo ctx t st = case A.index ctx.tempos st.ti of
  Just tp | tp.tick <= t -> pushTempoUpTo ctx t (push ("t" <> fmtQ tp.bpm) st { ti = st.ti + 1 })
  _ -> st

-- | 音長の記号の並び。最初の記号は、既定の音長 (l) と同じなら省略する (タイでつなぐ 2 つ目以降は省略できない)
lenTok :: EmitCtx -> Number -> Array String
lenTok ctx ticks = A.mapWithIndex (\i x -> if i == 0 && x == ctx.defTok then "" else x) (lenParts ticks)

-- | 時刻 a〜b の中 (両端を除く) の、小節線とテンポ変更の位置 (時刻順)。音や休符はここで区切って書く
cuts :: EmitCtx -> Number -> Number -> Array Number
cuts ctx a b =
  let
    bars = A.filter (_ < b) (map (\k -> N.floor (a / ctx.bar) * ctx.bar + ctx.bar * toN k) (A.range 1 (max 1 (truncI ((b - a) / ctx.bar) + 2))))
    cs = A.filter (\c -> c > a && c < b) ctx.cutTicks
  in
    A.nub (A.sort (bars <> cs))

-- | t が小節の頭なら '|' を書く
barMark :: EmitCtx -> Number -> Emit -> Emit
barMark ctx t st = if t > 0.0 && fmod t ctx.bar == 0.0 then push "|" st else st

-- | 時刻 a〜b の休符 (小節線とテンポ変更の位置で区切る)。区切りごとに、小節線とテンポ変更を書いてから
-- | r を書く。1 つの記号で書けない長さは r…&… にする
rest :: EmitCtx -> Number -> Number -> Emit -> Emit
rest ctx a b st0 =
  let
    step st c =
      let st' = pushTempoUpTo ctx st.s0 (barMark ctx st.s0 st.e)
      in { e: push ("r" <> S.joinWith "&" (lenTok ctx (c - st.s0))) st', s0: c }
  in
    (foldl step { e: st0, s0: a } (A.snoc (cuts ctx a b) b)).e

-- | オクターブを o にする (隣なら > <、それ以外は o)
setOct :: Int -> Emit -> Emit
setOct o st = case st.oct of
  Just cur | cur == o -> st
  Just cur | o == cur + 1 -> push ">" st { oct = Just o }
  Just cur | o == cur - 1 -> push "<" st { oct = Just o }
  _ -> push ("o" <> show o) st { oct = Just o }

-- | 同じ時刻に始まる音 (len はその中で一番長いもの)
type Group = { tick :: Number, len :: Number, notes :: Array SNote }

-- | 同じ時刻の打撃をまとめて書く (例 BH8)。ドラムはタイでつなげないので、1 つの記号で書けない長さや、
-- | 小節線をまたぐ分は休符にする。次の打撃までより長い音は、次の打撃の位置で切る。
-- | 音量は、同時に打つ音のうち一番大きいもの
rhythmGroup :: EmitCtx -> Emit -> { g :: Group, next :: Maybe Group } -> Emit
rhythmGroup ctx st { g, next } =
  if g.tick < st.tick then st -- 前の打撃と重なる (通常は起きない)
  else
    let
      p = ctx.part
      stA = if g.tick > st.tick then rest ctx st.tick g.tick st else st
      e = min (g.tick + g.len) (maybe N.infinity _.tick next)
      vol = fromMaybe p.vol (maximum (map (\h -> if h.vol >= 0 then h.vol else p.vol) g.notes))
      stB = pushTempoUpTo ctx g.tick (barMark ctx g.tick stA)
      stC = if vol /= stB.vol then push ("v" <> show vol) stB { vol = vol } else stB
      letters = S.joinWith "" (map Mml.drumChar (A.sort (A.nub (map _.drum g.notes))))
      cs = cuts ctx g.tick e
      first = fromMaybe e (A.head cs)
      toks = lenTok ctx (first - g.tick)
      stD = push (letters <> fromMaybe "" (A.head toks)) stC
      stE = if A.length toks > 1 then push ("r" <> S.joinWith "&" (A.drop 1 toks)) stD else stD
      stF = if not (A.null cs) then rest ctx first e stE else stE
    in
      stF { tick = e }

-- | 同じ時刻の音 (1 音か和音) を書く。長い音は小節線とテンポ変更の位置でタイに分ける。
-- | 音色・音量などは一番低い音の指定を使い、長さは一番長い音に合わせる。
-- | 次の音がすぐ後ろに続く違う高さの単音で、この単音にスラーが付いていれば、末尾に & を付ける。
-- | 前の音と重なる分は書かない (重なりは resolveOverlaps で除いてあるので、通常は起きない)
melodyGroup :: EmitCtx -> Emit -> { g :: Group, next :: Maybe Group } -> Emit
melodyGroup ctx st { g, next } =
  if g.tick < st.tick then st
  else
    let
      stA = if g.tick > st.tick then rest ctx st.tick g.tick st else st
      stB = pushTempoUpTo ctx g.tick (barMark ctx g.tick stA)
      notes = sortWithImpl (\a b -> toN (a.note - b.note)) g.notes
      n = fromMaybe (mkNote 0.0 0.0 middleC (-1)) (A.head notes)
      chord = A.length notes > 1
      slur = not chord && n.slur
      stC = noteParams ctx.part n slur stB
      body = if chord then chordBody ctx notes stC else noteBody ctx n.note stC
      e = g.tick + g.len
      stD = tied ctx g.tick e body.text body.st
      -- スラー (次の違う音へ & でつなぐ)
      stE = case next of
        Just nx | slur && nx.tick == e && A.length nx.notes == 1 && map _.note (A.head nx.notes) /= Just n.note ->
          stD { out = modifyHead (_ <> "&") stD.out }
        _ -> stD
    in
      stE { tick = e }

-- | 音色・音量・定位・ビブラート・ゲートが変わるときだけ書く (スラーの音ではゲートを変えない)
noteParams :: Part -> SNote -> Boolean -> Emit -> Emit
noteParams p n slur st =
  let
    patch = if n.patch >= 0 then n.patch else p.patch
    vol = if n.vol >= 0 then n.vol else p.vol
    pan = if n.pan >= 0 then n.pan else p.pan
    modDepth = if n.modDepth >= 0 then n.modDepth else p.modDepth
    q = if n.q >= 0.0 then n.q else p.q
    st1 = if patch /= st.patch then push ("@" <> show patch) st { patch = patch } else st
    st2 = if vol /= st1.vol then push ("v" <> show vol) st1 { vol = vol } else st1
    st3 = if pan /= st2.pan then push ("p" <> show pan) st2 { pan = pan } else st2
    st4 = if modDepth /= st3.modDepth then push ("m" <> show modDepth) st3 { modDepth = modDepth } else st3
  in
    if not slur && q /= st4.q then push ("q" <> fmtQ q) st4 { q = q } else st4

-- | MIDI ノート番号の、調に合わせた音名とオクターブ
spelled :: Int -> Int -> { oct :: Int, name :: String }
spelled key midi =
  let sp = spell (clampI noteMin noteMax midi) key
  in { oct: clampI 0 Mml.maxOctave (divF sp.d 7), name: letterName (modP sp.d 7) <> (if sp.acc > 0 then "+" else if sp.acc < 0 then "-" else "") }
  where
  letterName k = SCU.slice k (k + 1) lettersS

-- | 単音の音名 (text)。オクターブが変わるときは、先に o / > / < を書いた状態 (st) を返す
noteBody :: EmitCtx -> Int -> Emit -> { text :: String, st :: Emit }
noteBody ctx midi st =
  let sp = spelled ctx.key midi
  in { text: sp.name, st: setOct sp.oct st }

-- | 和音: 一番低い音のオクターブにして、中では > で上げる (和音の中のオクターブ指定はその場限り)
chordBody :: EmitCtx -> Array SNote -> Emit -> { text :: String, st :: Emit }
chordBody ctx notes st =
  let
    sps = map (spelled ctx.key) (A.nub (map (\x -> clampI noteMin noteMax x.note) notes))
    o0 = fromMaybe Mml.defaultOctave (_.oct <$> A.head sps)
    inner = foldl (\acc sp -> let ups = max 0 (sp.oct - acc.o) in { o: acc.o + ups, s: acc.s <> S.joinWith "" (A.replicate ups ">") <> sp.name }) { o: o0, s: "" } sps
  in
    { text: "'" <> inner.s <> "'", st: setOct o0 st }

-- | 音 (body) を時刻 a〜e の長さで書く。小節線とテンポ変更の位置で区切り、& でつなぐ (例 c4& | c8)。
-- | テンポ変更がこの音の途中にくる (ほかに置けるパートがなかった) ときは、タイを切って弾き直す
tied :: EmitCtx -> Number -> Number -> String -> Emit -> Emit
tied ctx a e body st0 =
  (foldl step { st: st0, s0: a } (A.mapWithIndex Tuple (A.snoc (cuts ctx a e) e))).st
  where
  step acc (Tuple ci c) =
    let
      acc1 =
        if ci > 0 then
          let stM = barMark ctx acc.s0 acc.st
          in
            -- ここでテンポが変わる (他に置けるパートがなかった) ときはタイを切って弾き直す
            case A.index ctx.tempos stM.ti of
              Just tp | tp.tick <= acc.s0 -> pushTempoUpTo ctx acc.s0 (stM { out = dropTie stM.out })
              _ -> stM
        else acc.st
      tok = body <> S.joinWith "&" (lenTok ctx (c - acc.s0)) <> (if c < e then "&" else "")
    in
      { st: push tok acc1, s0: c }

-- | 先頭 (最後に足した語) を f で変える
modifyHead :: forall a. (a -> a) -> List a -> List a
modifyHead f = case _ of
  x : xs -> f x : xs
  Nil -> Nil

-- | 最後の '|' でないトークンの末尾の & を消す
dropTie :: List String -> List String
dropTie = case _ of
  "|" : xs -> "|" : dropTie xs
  t : xs -> (if SCU.takeRight 1 t == "&" then SCU.dropRight 1 t else t) : xs
  Nil -> Nil

-- | 同じ時刻の音をまとめる (notes は tick 順)
groupsOf :: Array SNote -> Array Group
groupsOf notes = map group (A.groupBy (\a b -> a.tick == b.tick) notes)
  where
  group g =
    let first = NEA.head g
    in { tick: first.tick, len: foldl (\m n -> max m n.len) first.len g, notes: NEA.toArray g }

-- | 小数の余り (a mod b)
fmod :: Number -> Number -> Number
fmod a b = a - b * N.trunc (a / b)

-- ---------------------------------------------------------------- 重なりの解決
-- | 置いた音符 (placed の id) と重なる他の音符を消す・切り詰める。
-- | メロディは「同じ時刻に始まる音 = 和音 (長さをそろえる)」の並び。join なら同じ時刻の音を残して和音にし、
-- | そうでなければ置き換える。
resolveOverlaps :: Set.Set Int -> Boolean -> Part -> Part
resolveOverlaps placed join p
  | p.rhythm =
      let
        keys = Set.fromFoldable (map (\n -> Tuple n.tick n.drum) (A.filter isPlaced p.notes))
      in
        p { notes = A.filter (\n -> isPlaced n || not (Set.member (Tuple n.tick n.drum) keys)) p.notes }
      where
      isPlaced n = Set.member n.id placed
  | otherwise =
      let
        isPlaced n = Set.member n.id placed
        pl = A.filter isPlaced p.notes
        ticks = A.sort (A.nub (map _.tick pl))
        -- 置いた音どうし: 同じ時刻は長さをそろえ、前の和音が次の和音に食い込むなら切り詰める
        spans0 = ticks <#> \t ->
          let len = fromMaybe 0.0 (maximum (map _.len (A.filter (\n -> n.tick == t) pl)))
          in { s: t, e: t + len }
        spans = A.mapWithIndex (\i sp -> case A.index spans0 (i + 1) of
            Just nx | sp.e > nx.s -> sp { e = nx.s }
            _ -> sp) spans0
        spanOf t = A.find (\sp -> sp.s == t) spans
        lenAdj = map (\n -> if isPlaced n then (case spanOf n.tick of
            Just sp -> n { len = sp.e - sp.s }
            Nothing -> n) else n) p.notes
        -- 同じ時刻・同じ高さの重複は 1 つにする
        dedup = (foldl (\acc n ->
          if not (isPlaced n) then acc { out = A.snoc acc.out n }
          else if n.len <= 0.0 then acc
          else if Set.member (Tuple n.tick n.note) acc.seen then acc
          else { out: A.snoc acc.out n, seen: Set.insert (Tuple n.tick n.note) acc.seen }) { out: [], seen: Set.empty } lenAdj).out
        applySpan notes sp =
          if sp.e <= sp.s then notes
          else
            let pitches = map _.note (A.filter (\n -> isPlaced n && n.tick == sp.s) notes)
            in A.mapMaybe (\n ->
              if isPlaced n then Just n
              else
                let ns = n.tick
                    ne = n.tick + n.len
                in
                  if ne <= sp.s || ns >= sp.e then Just n
                  else if ns == sp.s then (if join && not (A.elem n.note pitches) then Just n { len = sp.e - sp.s } else Nothing)
                  else if ns < sp.s then Just n { len = sp.s - ns } -- 前から重なる音は切り詰める。範囲内で始まる音は消す
                  else Nothing) notes
      in
        p { notes = foldl applySpan dedup spans }

-- | 範囲 [s, e) の音符を消す (休符入力)
clearRange :: Number -> Number -> Part -> Part
clearRange s e p = p { notes = A.mapMaybe f p.notes }
  where
  f n =
    let
      ns = n.tick
      ne = n.tick + n.len
    in
      if ne <= s || ns >= e then Just n
      else if p.rhythm then (if ns < s then Just n else Nothing)
      else if ns < s then Just n { len = s - ns }
      else Nothing

-- ---------------------------------------------------------------- テンポ (tick ⇄ 秒)
tempoSegs :: Array Mml.Tempo -> Array Mml.TempoSeg
tempoSegs = Mml.makeTempoMap

-- | ティック → 秒。テンポ変化を考慮する
tickToSec :: Array Mml.Tempo -> Number -> Number
tickToSec tempos = Mml.toSecWith (tempoSegs tempos)

-- | 秒 → ティック (tickToSec の逆)。テンポ変化を考慮する
secToTick :: Array Mml.Tempo -> Number -> Number
secToTick tempos sec =
  let
    segs = tempoSegs tempos
    g0 = fromMaybe { tick: 0.0, sec: 0.0, spt: 1.0, bpm: Mml.defaultBpm } (A.head segs)
    g = foldl (\acc sg -> if sg.sec <= sec then sg else acc) g0 segs
  in
    g.tick + (sec - g.sec) / g.spt

