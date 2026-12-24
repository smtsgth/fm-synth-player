-- | MML (Music Macro Language) パーサ
-- |
-- | 書式: 行頭にトラック名 + 空白 + MML。同じトラック名の行は連結される。
-- |       トラック名は大文字 1 文字 + 数字 (省略可)。例: A, B, Q, A2, C10。R だけはリズムトラック。
-- |       メロディのトラックは 32 個まで。ボイスは最初に出てきた順に、トラックの最大同時発音数 (和音の音数) ぶん割り当てる。
-- |       ';' 以降はコメント。トラック名のない行は直前のトラック (最初なら A) の続き。
-- |       '#' で始まる行は無視される (楽譜エディタ用の "#meter 3/4" などの指定に使う)。
-- |
-- | リズムトラック R: 大文字 1 文字がドラム 1 種類。並べて書くと同時に鳴る (例 "BH8 H8 SH8 H8")
-- |   B バスドラム / S スネア / H クローズハイハット / O オープンハイハット / C クラッシュ / Y ライド
-- |   T ハイタム / M ミッドタム / L ロータム / P クラップ / W リムショット / K カウベル
-- |   F フロアタム / G ハイコンガ / U ローコンガ / N タンバリン / X シェイカー / Q クラベス
-- |   H と O は同じボイスなので、クローズがオープンの余韻を止める。
-- |
-- | 和音: 'ceg'4 のように ' で囲んだ音を同時に鳴らす。中の > < o はその和音の中だけで有効。
-- |   'ceg'4&8 や 'ceg'4&'ceg'8 でタイ。
module Mml
  ( Note
  , Track
  , Event
  , Tempo
  , TempoSeg
  , Song
  , compile
  , tpq
  , whole
  , drums
  , drumChar
  , drumVoice
  , drumVoiceBase
  , maxTracks
  , melodicVoices
  , volToGain
  , toSecWith
  , drumIndex
  ) where

import Prelude

import Control.Monad.ST (ST, run, while)
import Data.Array as A
import Data.Array.ST as STA
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (pow)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (match, split, replace, test) as Re
import Data.String.Regex.Flags (noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as Ref
import Data.Array.NonEmpty as NEA
import Data.Tuple.Nested ((/\))
import Util (clampI, clampN, codeAt, fromCharCodes, parseNum, sortWithImpl, truncI, toN)

-- | 1 四分音符あたりのティック数 (時間の最小単位)。48 なら 32 分音符 = 6 ティック、3 連符も割り切れる
tpq :: Int
tpq = 48

-- | 全音符の長さ (ティック)
whole :: Number
whole = toN (tpq * 4)

-- | トラック (パート) の最大数。これを超える分は無視してエラーにする
maxTracks :: Int
maxTracks = 32

-- | メロディ用のボイス 0〜223 (和音の分も含む)
melodicVoices :: Int
melodicVoices = 224

-- | リズムトラックの文字の並び。文字の位置がドラム番号 (0〜17) になる
-- | B バスドラム S スネア H クローズHH O オープンHH C クラッシュ Y ライド T ハイタム M ミッドタム L ロータム
-- | P クラップ W リム K カウベル F フロアタム G ハイコンガ U ローコンガ N タンバリン X シェイカー Q クラベス
drums :: String
drums = "BSHOCYTMLPWKFGUNXQ"

-- | ドラム番号 → リズムトラックの文字 (B, S, H …)
drumChar :: Int -> String
drumChar d = SCU.slice d (d + 1) drums

-- | ドラム用のボイス 112〜128
drumVoiceBase :: Int
drumVoiceBase = melodicVoices

-- | ドラムの番号 (DRUMS の何番目か) → ボイス (H と O は同じ)
drumVoice :: Int -> Int
drumVoice k = fromMaybe 0 (A.index [ 0, 1, 2, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16 ] k)

-- | 文字 → ドラム番号 (無ければ -1)
drumIndex :: Char -> Int
drumIndex c = fromMaybe (-1) (SCU.indexOf (S.Pattern (SCU.singleton c)) drums)

-- | 繰り返し ([ ] と :) を展開した後の最大文字数。入れ子の繰り返しで巨大になって固まるのを防ぐ
maxExpanded :: Int
maxExpanded = 2000000

-- | 1 つの和音に書ける音の最大数
maxChord :: Int
maxChord = 16

-- | リズムトラックの名前 (パート名 R)
rhythmName :: String
rhythmName = "R"

-- | 1 段 2 dB
volToGain :: Int -> Number
volToGain v = if v <= 0 then 0.0 else pow 10.0 ((-(toN (15 - v)) * 2.0) / 20.0)

-- | 音符。ドラムは drum >= 0 (note は -1)、メロディは drum = -1
type Note =
  { tick :: Number
  , gate :: Number
  , len :: Number
  , note :: Int
  , drum :: Int
  , gain :: Number
  , vol :: Int
  , patch :: Int
  , pan :: Int
  , legato :: Boolean
  , lane :: Int
  }

type Track =
  { name :: String
  , rhythm :: Boolean
  , notes :: Array Note
  , endTick :: Number
  , lanes :: Int
  , voice :: Int
  }

-- | 時刻 (秒) 順に並んだイベント。on = false ならノートオフ
type Event =
  { time :: Number
  , on :: Boolean
  , v :: Int
  , note :: Int
  , drum :: Int
  , gain :: Number
  , pan :: Int
  , patch :: Int
  , track :: String
  }

type Tempo = { tick :: Number, bpm :: Number }

type TempoSeg = { tick :: Number, sec :: Number, spt :: Number, bpm :: Number }

type Song =
  { tracks :: Array Track
  , events :: Array Event
  , duration :: Number
  , bpm :: Number
  , errors :: Array String
  , tempos :: Array Tempo
  , endTick :: Number
  , segs :: Array TempoSeg
  }

-- 文字コード
cSpace :: Int
cSpace = 32
-- | 以下 c〜 は文字コード (数) の別名。MML を 1 文字ずつ数値で調べるので、記号に名前を付けてある
-- | (Space/Tab/LF/CR、| & ^ % . + - # ' [ ] : > <)
cTab :: Int
cTab = 9
cLF :: Int
cLF = 10
cCR :: Int
cCR = 13
cBar :: Int
cBar = 124
cAmp :: Int
cAmp = 38
cHat :: Int
cHat = 94
cPct :: Int
cPct = 37
cDot :: Int
cDot = 46
cPlus :: Int
cPlus = 43
cMinus :: Int
cMinus = 45
cSharp :: Int
cSharp = 35
cQuote :: Int
cQuote = 39
cLBr :: Int
cLBr = 91
cRBr :: Int
cRBr = 93
cColon :: Int
cColon = 58
cGt :: Int
cGt = 62
cLt :: Int
cLt = 60

-- | 文字コードが数字 (0〜9) か
isDigit :: Int -> Boolean
isDigit c = c >= 48 && c <= 57

-- | 文字コードが空白か (半角・全角スペース、タブ、改行などを含む)
isWs :: Int -> Boolean
isWs c = c == cSpace || c == cTab || c == cLF || c == cCR || c == 11 || c == 12 || c == 160 || c == 0x3000

-- | 文字コードが英大文字か
isUpper :: Int -> Boolean
isUpper c = c >= 65 && c <= 90

-- | 英大文字なら小文字にする (MML の音名・コマンドは大文字小文字を区別しない)
lower :: Int -> Int
lower c = if isUpper c then c + 32 else c

-- | c d e f g a b の半音 (それ以外は -1)
noteOff :: Int -> Int
noteOff c = case c of
  99 -> 0
  100 -> 2
  101 -> 4
  102 -> 5
  103 -> 7
  97 -> 9
  98 -> 11
  _ -> -1

-- | 文字コード → 1 文字の文字列 (負なら空)
chr :: Int -> String
chr c = if c < 0 then "" else fromCharCodes [ c ]

-- | トラックごとに MML を集める (出てきた順)
splitTracks :: String -> { names :: Array String, srcs :: Array String, errors :: Array String }
splitTracks text = run do
  names <- STA.new
  srcs <- STA.new
  errors <- STA.new
  lastRef <- Ref.new Nothing
  let
    lines = Re.split (Re.unsafeRegex "\\r?\\n" Re.noFlags) text
    reComment = Re.unsafeRegex ";.*$" Re.noFlags
    reSkip = Re.unsafeRegex "^\\s*(#|\\/\\/)" Re.noFlags
    reHead = Re.unsafeRegex "^\\s*([A-Z]\\d*)(?:\\s+|$)(.*)$" Re.noFlags
  for_ (A.mapWithIndex (\i l -> { i, l }) lines) \{ i: li, l: raw } -> do
    let line = Re.replace reComment "" raw
    if S.trim line == "" || Re.test reSkip line then pure unit
    else do
      lastName <- Ref.read lastRef
      let
        nb = case Re.match reHead line of
          Just m | Just (Just n) <- NEA.index m 1 -> { name: n, body: fromMaybe "" (join (NEA.index m 2)) }
          _ -> { name: fromMaybe "A" lastName, body: line }
      ns <- STA.freeze names
      case A.elemIndex nb.name ns of
        Just k -> do
          ss <- STA.freeze srcs
          _ <- STA.poke k (fromMaybe "" (A.index ss k) <> " " <> nb.body) srcs
          void $ Ref.write (Just nb.name) lastRef
        Nothing ->
          if nb.name /= rhythmName && A.length (A.filter (_ /= rhythmName) ns) >= maxTracks then
            void $ STA.push (show (li + 1) <> "行目: メロディのトラックは " <> show maxTracks <> " 個までです (" <> nb.name <> " は無視します)") errors
          else do
            _ <- STA.push nb.name names
            _ <- STA.push (" " <> nb.body) srcs
            void $ Ref.write (Just nb.name) lastRef
  n <- STA.freeze names
  s <- STA.freeze srcs
  e <- STA.freeze errors
  pure { names: n, srcs: s, errors: e }

-- | [ ... ]n のループを展開する。':' は最終回にそこで抜ける。
expandLoops :: String -> String -> { out :: Either String String, errors :: Array String }
expandLoops src track = run do
  iR <- Ref.new 0
  totalR <- Ref.new 0
  errs <- STA.new
  -- 位置と長さは UTF-16 単位 (codeAt・SCU.slice と同じ数え方。下の Reader の説明を参照)
  let len = SCU.length src
  -- seq: 部分 (':' で区切る) の配列を返す。展開が大きすぎれば Left
  let
    seq inLoop = do
      parts <- STA.new
      cur <- Ref.new ""
      res <- Ref.new Nothing
      done <- Ref.new false
      while ((\d r i -> not d && r == Nothing && i < len) <$> Ref.read done <*> Ref.read res <*> Ref.read iR) do
        i <- Ref.read iR
        let ch = codeAt i src
        if ch == cLBr then do
          _ <- Ref.write (i + 1) iR
          body <- seq true
          case body of
            Left e -> void $ Ref.write (Just e) res
            Right bodyParts -> do
              j <- Ref.read iR
              let
                digits = countDigits src j
                count = if digits > 0 then fromMaybe 2 (Int.fromString (SCU.slice j (j + digits) src)) else 2
              _ <- Ref.write (j + digits) iR
              -- 繰り返しの境目に空白を入れる (リズムトラックで "…H" と "B…" がつながって 1 打にならないように)
              outR <- Ref.new " "
              k <- Ref.new 0
              while ((\kk r -> kk < count && r == Nothing) <$> Ref.read k <*> Ref.read res) do
                kk <- Ref.read k
                o <- Ref.read outR
                let
                  first = fromMaybe "" (A.head bodyParts)
                  rest = if kk < count - 1 then S.joinWith "" (A.drop 1 bodyParts) else ""
                  o' = o <> first <> rest <> " "
                _ <- Ref.write o' outR
                t <- Ref.modify (_ + SCU.length o') totalR
                when (t > maxExpanded) $ void $ Ref.write (Just ("トラック" <> track <> ": ループの展開結果が大きすぎます")) res
                void $ Ref.write (kk + 1) k
              o <- Ref.read outR
              void $ Ref.modify (_ <> o) cur
        else if ch == cRBr then do
          if not inLoop then do
            _ <- STA.push ("トラック" <> track <> ": 対応する '[' のない ']' があります") errs
            void $ Ref.write (i + 1) iR
          else do
            _ <- Ref.write (i + 1) iR
            void $ Ref.write true done
        else if ch == cColon && inLoop then do
          c <- Ref.read cur
          _ <- STA.push c parts
          _ <- Ref.write "" cur
          void $ Ref.write (i + 1) iR
        else do
          -- 特別な文字が出るまでまとめて写す
          let j = scanPlain src i len inLoop
          _ <- Ref.modify (_ <> SCU.slice i j src) cur
          void $ Ref.write j iR
      d <- Ref.read done
      when (inLoop && not d) $ void $ STA.push ("トラック" <> track <> ": ']' が閉じられていません") errs
      r <- Ref.read res
      case r of
        Just e -> pure (Left e)
        Nothing -> do
          c <- Ref.read cur
          _ <- STA.push c parts
          Right <$> STA.freeze parts
  top <- seq false
  e <- STA.freeze errs
  pure { out: map (S.joinWith "") top, errors: e }

-- | [ ] : 以外の文字が続くところまで (位置は UTF-16 単位。codeAt・SCU.slice と同じ数え方)
scanPlain :: String -> Int -> Int -> Boolean -> Int
scanPlain s i len inLoop = go (i + 1)
  where
  go j
    | j >= len = j
    | otherwise =
        let c = codeAt j s in if c == cLBr || c == cRBr || (c == cColon && inLoop) then j else go (j + 1)

-- | s の i 番目から数字が何文字続くか
countDigits :: String -> Int -> Int
countDigits s i = go i
  where
  go j = if isDigit (codeAt j s) then go (j + 1) else j - i

-- | トラック 1 本を音符の列にする
compileTrack
  :: forall r
   . String
  -> String
  -> STA.STArray r Tempo
  -> STA.STArray r String
  -> ST r (Either String { notes :: Array Note, endTick :: Number, lanes :: Int })
compileTrack name src tempos errors = do
  let ex = expandLoops src name
  for_ ex.errors \e -> STA.push e errors
  case ex.out of
    Left e -> pure (Left e)
    Right s -> Right <$> compileBody name s tempos errors

-- | 展開済みのトラック 1 本を先頭から 1 文字ずつ読み、音符の列にする。
-- |
-- | 最初の 1 文字を見て、次の読み取り関数へ渡す (途中の状態は Reader にまとめてある)。
-- |   空白・小節線 '|'              読み飛ばす
-- |   大文字 (リズムトラックのみ)   readDrums       ドラムの打撃
-- |   a〜g                          readNote        音符
-- |   '                             readChordNotes  和音
-- |   r                             readRest        休符
-- |   それ以外                      readCommand     o l t v @ q p k などの指定
-- | メロディのトラックは大文字・小文字を区別しない。リズムトラックでは大文字がドラム、小文字が休符と指定になる。
-- | 返り値の lanes はこのトラックが同時に使う音の数 (和音の最大音数。ボイスの割り当てに使う)
compileBody
  :: forall r
   . String
  -> String
  -> STA.STArray r Tempo
  -> STA.STArray r String
  -> ST r { notes :: Array Note, endTick :: Number, lanes :: Int }
compileBody name s tempos errors = do
  rd <- newReader name s tempos errors
  let rhythm = name == rhythmName
  while ((_ < rd.end) <$> Ref.read rd.pos) do
    raw <- peek rd
    let c = lower raw -- 音符とコマンドは小文字にそろえて調べる
    if isWs c || c == cBar then advance rd 1
    -- ドラムはここでは読み進めない (readDrums が、続く大文字もまとめて読む)
    else if rhythm && isUpper raw then readDrums rd
    else do
      advance rd 1 -- 下の読み取り関数は、最初の 1 文字を読んだ後の位置から読む
      len <- Ref.read rd.len -- 既定の音長 (l)。音長を省略した音符・和音・休符が使う
      if noteOff c >= 0 then
        if rhythm then do
          report rd ("リズムトラックでは音符 '" <> chr raw <> "' は使えません (ドラムは大文字)")
          void $ readLength rd len
        else readNote rd len c
      else if c == cQuote then
        if rhythm then do
          -- 閉じの ' まで読み飛ばす
          report rd "リズムトラックでは和音 ' ' は使えません"
          while ((\j -> j < rd.end && codeAt j s /= cQuote) <$> Ref.read rd.pos) (advance rd 1)
          advance rd 1
        else readChordNotes rd len
      else if c == 114 then readRest rd len -- r
      else readCommand rd len c raw
  ns <- STA.freeze rd.notes
  endTick <- Ref.read rd.tick
  pure { notes: ns, endTick, lanes: foldl (\m n -> max m (n.lane + 1)) 1 ns }

-- ------------------------------------------------------------------ 読み取り中の状態と、小さな読み取り

-- | トラック 1 本を読んでいる途中の状態。読み位置と、指定 (コマンド) で変わる現在値を ST の参照で持つ。
-- |
-- | 読み取り関数はこの Reader を受け取り、pos を進めながら notes などへ書き足す。
-- | ST を使うので、compile は外から見て純粋な関数のまま、中では手続き型の読み取りができる。
-- |
-- | 位置は UTF-16 単位 (codeAt や Data.String.CodeUnits と同じ数え方)。
-- | Data.String の length・slice はコードポイント単位で、呼ぶたびに長さに比例した時間がかかるので使わない
-- | (使うと長い曲でとても遅くなり、絵文字などがあると位置もずれる)
type Reader r =
  { src :: String -- 読んでいる本文 (繰り返しは展開済み)
  , name :: String -- トラック名 (エラーの表示に使う)
  , end :: Int -- src の長さ
  , pos :: STRef r Int -- 読み位置 (文字の番号)
  , tick :: STRef r Number -- 現在の時刻 (ティック)
  , oct :: STRef r Int -- オクターブ (o > <)
  , len :: STRef r Number -- 既定の音長 (l)
  , vol :: STRef r Int -- 音量 (v ( ))
  , patch :: STRef r Int -- 音色 (@)
  , pan :: STRef r Int -- 定位 (p)
  , q :: STRef r Number -- ゲート (q。音長の q/8 だけ鳴らす)
  , trans :: STRef r Int -- 移調 (k)
  , errCount :: STRef r Int -- このトラックのエラーの数 (記録するのは 5 件まで)
  , notes :: STA.STArray r Note -- 読み取った音符 (出てきた順)
  , tempos :: STA.STArray r Tempo -- テンポの指定 t (全トラックで共有する)
  , errors :: STA.STArray r String -- エラーの一覧 (全トラックで共有する)
  }

-- | 読み始めの状態を作る。最初の値は o4 (このとき c が中央のド = 60)、l4、v12、@0、p64 (中央)、
-- | q7 (音長の 7/8 だけ鳴らす)、移調なし
newReader :: forall r. String -> String -> STA.STArray r Tempo -> STA.STArray r String -> ST r (Reader r)
newReader name src tempos errors = do
  notes <- STA.new
  pos <- Ref.new 0
  tick <- Ref.new 0.0
  oct <- Ref.new 4
  len <- Ref.new (whole / 4.0)
  vol <- Ref.new 12
  patch <- Ref.new 0
  pan <- Ref.new 64
  q <- Ref.new 7.0
  trans <- Ref.new 0
  errCount <- Ref.new 0
  pure { src, name, end: SCU.length src, pos, tick, oct, len, vol, patch, pan, q, trans, errCount, notes, tempos, errors }

-- | 読み位置の文字コード (末尾を越えたら -1)
peek :: forall r. Reader r -> ST r Int
peek rd = (\i -> codeAt i rd.src) <$> Ref.read rd.pos

-- | 読み位置を n 文字進める
advance :: forall r. Reader r -> Int -> ST r Unit
advance rd n = void $ Ref.modify (_ + n) rd.pos

-- | エラーを記録する (1 トラックにつき 5 件まで)
report :: forall r. Reader r -> String -> ST r Unit
report rd msg = do
  n <- Ref.modify (_ + 1) rd.errCount
  when (n <= 5) $ void $ STA.push ("トラック" <> rd.name <> ": " <> msg) rd.errors

-- | 読み取った音符を 1 つ追加する
pushNote :: forall r. Reader r -> Note -> ST r Unit
pushNote rd n = void $ STA.push n rd.notes

-- | 符号のない数を読む (/\d+(\.\d+)?/)。数字がなければ Nothing (読み位置はそのまま)。
-- | 小数はテンポ (t92.5) などで使う
readUInt :: forall r. Reader r -> ST r (Maybe Number)
readUInt rd = do
  i <- Ref.read rd.pos
  let d = countDigits rd.src i
  if d == 0 then pure Nothing
  else do
    let
      j = i + d
      frac = if codeAt j rd.src == cDot && isDigit (codeAt (j + 1) rd.src) then 1 + countDigits rd.src (j + 1) else 0
      e = j + frac
    _ <- Ref.write e rd.pos
    pure (parseNum (SCU.slice i e rd.src))

-- | 符号つきの整数を読む (/[+-]?\d+/)。移調 k で使う。
-- | 数字がなければ Nothing (符号だけのときは読み進めない)
readInt :: forall r. Reader r -> ST r (Maybe Int)
readInt rd = do
  i <- Ref.read rd.pos
  let
    sign = codeAt i rd.src
    st = if sign == cPlus || sign == cMinus then i + 1 else i
    d = countDigits rd.src st
  if d == 0 then pure Nothing
  else do
    _ <- Ref.write (st + d) rd.pos
    let n = fromMaybe 0 (Int.fromString (SCU.slice st (st + d) rd.src))
    pure (Just (if sign == cMinus then -n else n))

-- | 空白と小節線 '|' を読み飛ばす (タイ '&' の前後などで使う)
skipWs :: forall r. Reader r -> ST r Unit
skipWs rd = do
  i <- Ref.read rd.pos
  let
    go j = if j < rd.end && (isWs (codeAt j rd.src) || codeAt j rd.src == cBar) then go (j + 1) else j
  void $ Ref.write (go i) rd.pos

-- | 音長を読んで、ティック数で返す。
-- |   数字 n   n 分音符 (4 = 48 ティック、8 = 24、12 = 3 連の 8 分 = 16)
-- |   %n       n ティックそのまま
-- |   省略     既定値 def
-- | 続く '.' は付点。直前に足した長さの半分をさらに足す (4.. なら 48 + 24 + 12)。
-- | 数字の 0 はエラーにして def を使う
readLength :: forall r. Reader r -> Number -> ST r Number
readLength rd def = do
  c <- peek rd
  t0 <-
    if c == cPct then do
      advance rd 1
      n <- readUInt rd
      pure (fromMaybe def n)
    else do
      n <- readUInt rd
      case n of
        Nothing -> pure def
        Just x | x <= 0.0 -> report rd "音長 0 は使えません" *> pure def
        Just x -> pure (whole / x)
  tR <- Ref.new t0
  dR <- Ref.new t0
  while ((_ == cDot) <$> peek rd) do
    advance rd 1
    d <- Ref.modify (_ / 2.0) dR
    void $ Ref.modify (_ + d) tR
  Ref.read tR

-- | 音名の文字 letter (小文字の文字コード。読み済み) に続く # + - を読み、MIDI ノート番号を返す。
-- | # と + は半音上げ、- は半音下げで、いくつでも重ねられる。
-- | 番号 = (オクターブ + 1) × 12 + 半音 + 移調。0〜127 に入るかは呼ぶ側で調べる
readPitch :: forall r. Reader r -> Int -> ST r Int
readPitch rd letter = do
  semi <- Ref.new (noteOff letter)
  let
    loop = do
      c <- peek rd
      if c == cPlus || c == cSharp then advance rd 1 *> void (Ref.modify (_ + 1) semi) *> loop
      else if c == cMinus then advance rd 1 *> void (Ref.modify (_ - 1) semi) *> loop
      else pure unit
  loop
  o <- Ref.read rd.oct
  tr <- Ref.read rd.trans
  sm <- Ref.read semi
  pure ((o + 1) * 12 + sm + tr)

-- | ' の直後から閉じ ' までを読んで、音程の配列 (低い順、重複なし) を返す。
-- |   - 中のオクターブ指定 (o > <) は和音の中だけで、閉じると元に戻る
-- |   - 音名の後ろの数字は無視する (和音の音長は閉じ ' の後ろに書く)
-- |   - maxChord (16) 音を超えた分は、高い音から省く
-- |   - 閉じ ' がないときと、音が 1 つもないときは Nothing
readChord :: forall r. Reader r -> ST r (Maybe (Array Int))
readChord rd = do
  saveOct <- Ref.read rd.oct
  out <- Ref.new []
  let
    loop = do
      i <- Ref.read rd.pos
      if i < rd.end && codeAt i rd.src /= cQuote then do
        let ch = lower (codeAt i rd.src)
        advance rd 1
        if isWs ch then loop
        else if noteOff ch >= 0 then do
          m <- readPitch rd ch
          void $ Ref.modify (\xs -> if A.elem m xs then xs else A.snoc xs m) out
          void (readUInt rd)
          loop
        else if ch == cGt then Ref.modify (\o -> min 8 (o + 1)) rd.oct *> loop
        else if ch == cLt then Ref.modify (\o -> max 0 (o - 1)) rd.oct *> loop
        else if ch == 111 then do
          n <- readUInt rd
          for_ n \x -> Ref.write (clampI 0 8 (truncI x)) rd.oct
          loop
        else do
          report rd ("和音の中では使えない文字 '" <> chr ch <> "' があります")
          loop
      else pure unit
  loop
  c <- peek rd
  if c /= cQuote then do
    report rd "和音の ' が閉じられていません"
    _ <- Ref.write saveOct rd.oct
    pure Nothing
  else do
    advance rd 1
    _ <- Ref.write saveOct rd.oct
    xs <- Ref.read out
    if A.null xs then pure Nothing
    else do
      let sorted = A.sort xs
      if A.length sorted > maxChord then do
        report rd ("和音は " <> show maxChord <> " 音までです")
        pure (Just (A.take maxChord sorted))
      else pure (Just sorted)

-- | 音長の始まりになる文字か (数字・%・付点)
isLenStart :: Int -> Boolean
isLenStart c = isDigit c || c == cPct || c == cDot

-- | タイ・スラーの印 '&' ('^' も同じ) があるか調べる。空白と小節線を飛ばした先にあれば、
-- | その後ろの空白も飛ばして true。なければ読み位置を元に戻して false
tieMark :: forall r. Reader r -> ST r Boolean
tieMark rd = do
  save <- Ref.read rd.pos
  skipWs rd
  c <- peek rd
  if c /= cAmp && c /= cHat then Ref.write save rd.pos *> pure false
  else advance rd 1 *> skipWs rd *> pure true

-- ------------------------------------------------------------------ 音符・和音・休符・ドラム・コマンド

-- | 音符 1 つを読む (音名の文字 letter は読み済み)。len は音長を省略したときの長さ。
-- | 音程 (# -)、音長の順に読み、続く & (^) でつなぐ。& の後ろが
-- |   音長 (c4&8)          タイ。長さを足す
-- |   同じ高さ (c4&c8)     タイ。長さを足す
-- |   違う高さ (c4&d4)     スラー。この音は次の音まで切れ目なく鳴らす (legato)。
-- |                        次の音は読まずに残し、次の周で普通の音符として読む
-- |   そのほか             & を読み捨てる
-- | 鳴らす長さ (gate) は、legato なら音長の全部、そうでなければ q/8。
-- | 音量 0 の音は鳴らさず、時間だけ進める
readNote :: forall r. Reader r -> Number -> Int -> ST r Unit
readNote rd len letter = do
  midi <- readPitch rd letter
  d0 <- readLength rd len
  durR <- Ref.new d0 -- タイで足した後の長さ
  legR <- Ref.new false -- 次の音へスラーでつながるか
  -- タイ / スラー: '&' の後が音長ならタイ、同じ音ならタイ、違う音ならスラー (レガート)
  goR <- Ref.new true -- & が続くあいだ読む
  while (Ref.read goR) do
    ok <- tieMark rd
    if not ok then void $ Ref.write false goR
    else do
      nc <- lower <$> peek rd
      if isLenStart nc then do
        d <- readLength rd len
        void $ Ref.modify (_ + d) durR
      else if noteOff nc >= 0 then do
        back <- Ref.read rd.pos -- 違う高さだったらここへ戻す
        advance rd 1
        m2 <- readPitch rd nc
        if m2 == midi then do
          d <- readLength rd len
          void $ Ref.modify (_ + d) durR
        else do
          _ <- Ref.write back rd.pos
          _ <- Ref.write true legR
          void $ Ref.write false goR
      else void $ Ref.write false goR
  dur <- Ref.read durR
  legato <- Ref.read legR
  vol <- Ref.read rd.vol
  tick <- Ref.read rd.tick
  q <- Ref.read rd.q
  patch <- Ref.read rd.patch
  pan <- Ref.read rd.pan
  if vol > 0 && midi >= 0 && midi < 128 then do
    let gate = if legato then dur else max 1.0 ((dur * q) / 8.0)
    pushNote rd { tick, gate, len: dur, note: midi, drum: -1, gain: volToGain vol, vol, patch, pan, legato, lane: 0 }
  else when (midi < 0 || midi >= 128) $ report rd ("音域外の音があります (" <> show midi <> ")")
  void $ Ref.write (tick + dur) rd.tick

-- | 和音 1 つを読む (最初の ' は読み済み)。音長は閉じ ' の後ろに書く。
-- | タイは &長さ か、まったく同じ音の和音 &'…' でつなぐ。和音にスラーはなく、q の割合だけ鳴らす。
-- | 音には低い順に lane = 0, 1, 2 … を付ける (トラックは lane の数だけボイスを使う)
readChordNotes :: forall r. Reader r -> Number -> ST r Unit
readChordNotes rd len = do
  mp <- readChord rd
  for_ mp \pitches -> do
    d0 <- readLength rd len
    durR <- Ref.new d0
    goR <- Ref.new true
    while (Ref.read goR) do
      ok <- tieMark rd
      if not ok then void $ Ref.write false goR
      else do
        nc <- peek rd
        if isLenStart nc then do
          d <- readLength rd len
          void $ Ref.modify (_ + d) durR
        else if nc == cQuote then do
          back <- Ref.read rd.pos -- 違う和音だったらここへ戻す
          advance rd 1
          p2 <- readChord rd
          if p2 == Just pitches then do
            d <- readLength rd len
            void $ Ref.modify (_ + d) durR
          else do
            _ <- Ref.write back rd.pos
            void $ Ref.write false goR
        else void $ Ref.write false goR
    dur <- Ref.read durR
    vol <- Ref.read rd.vol
    tick <- Ref.read rd.tick
    q <- Ref.read rd.q
    patch <- Ref.read rd.patch
    pan <- Ref.read rd.pan
    when (vol > 0) $ for_ (A.mapWithIndex (\lane m -> { lane, m }) pitches) \{ lane, m: midi } ->
      if midi < 0 || midi >= 128 then report rd ("音域外の音があります (" <> show midi <> ")")
      else pushNote rd { tick, gate: max 1.0 ((dur * q) / 8.0), len: dur, note: midi, drum: -1, gain: volToGain vol, vol, patch, pan, legato: false, lane }
    void $ Ref.write (tick + dur) rd.tick

-- | 休符を読む (r は読み済み)。&長さ (^長さ) で伸ばせる。
-- | & のすぐ後ろが長さでないときは & を残す (次の周で、知らない文字としてエラーになる)
readRest :: forall r. Reader r -> Number -> ST r Unit
readRest rd len = do
  d <- readLength rd len
  _ <- Ref.modify (_ + d) rd.tick
  goR <- Ref.new true
  while (Ref.read goR) do
    save <- Ref.read rd.pos
    skipWs rd
    j <- Ref.read rd.pos
    if (codeAt j rd.src == cAmp || codeAt j rd.src == cHat) && isLenStart (codeAt (j + 1) rd.src) then do
      advance rd 1
      d2 <- readLength rd len
      void $ Ref.modify (_ + d2) rd.tick
    else do
      _ <- Ref.write save rd.pos
      void $ Ref.write false goR

-- | ドラムを読む。続けて書いた大文字 (例 BH8) は同時に鳴らす 1 打にまとめ、その後ろの音長
-- | (省略なら l の長さ) だけ進む。gate は音長の全部。
-- | 音色と定位は再生するときにドラム音色から取るので、ここでは仮の値を入れる
readDrums :: forall r. Reader r -> ST r Unit
readDrums rd = do
  hits <- Ref.new []
  while ((\j -> j < rd.end && isUpper (codeAt j rd.src)) <$> Ref.read rd.pos) do
    ch <- peek rd
    let k = drumIndexCode ch
    if k < 0 then report rd ("不明なドラム '" <> chr ch <> "' (使えるのは " <> S.joinWith " " (map SCU.singleton (SCU.toCharArray drums)) <> ")")
    else void $ Ref.modify (\xs -> if A.elem k xs then xs else A.snoc xs k) hits
    advance rd 1
  len <- Ref.read rd.len
  dur <- readLength rd len
  vol <- Ref.read rd.vol
  tick <- Ref.read rd.tick
  hs <- Ref.read hits
  when (vol > 0) $ for_ hs \k ->
    pushNote rd { tick, gate: dur, len: dur, note: -1, drum: k, gain: volToGain vol, vol, patch: 0, pan: 64, legato: false, lane: 0 }
  void $ Ref.write (tick + dur) rd.tick

-- | 音符・休符以外の指定を読む (c は小文字にした文字コード、raw は書かれたままの文字コード。
-- | 指定の文字は読み済み)。
-- |   o n      オクターブ (0〜8)           > <         オクターブを 1 つ上げる・下げる
-- |   l 音長   既定の音長                  t n         テンポ (20〜400 BPM。この時刻から全トラックに効く)
-- |   v n      音量 (0〜15)                ( n、) n    音量を n 下げる・上げる (省略は 1)
-- |   @ n      音色番号                    q n         ゲート (1〜8。音長の q/8 だけ鳴らす)
-- |   p n      定位 (0〜127、64 が中央)    k ±n        移調 (半音)
-- | 必要な数字がないときや、知らない文字はエラーにする
readCommand :: forall r. Reader r -> Number -> Int -> Int -> ST r Unit
readCommand rd len c raw
  | c == 111 = withNumber rd "'o' の後に数字が必要です" \x -> void $ Ref.write (clampI 0 8 (truncI x)) rd.oct -- o
  | c == cGt = void $ Ref.modify (\o -> min 8 (o + 1)) rd.oct -- >
  | c == cLt = void $ Ref.modify (\o -> max 0 (o - 1)) rd.oct -- <
  | c == 108 = do -- l
      nc <- peek rd
      if not (isDigit nc || nc == cPct) then report rd "'l' の後に音長が必要です"
      else do
        l <- readLength rd len
        void $ Ref.write l rd.len
  | c == 116 = withNumber rd "'t' の後にテンポが必要です" \x -> do -- t
      tick <- Ref.read rd.tick
      void $ STA.push { tick, bpm: clampN 20.0 400.0 x } rd.tempos
  | c == 118 = withNumber rd "'v' の後に数字が必要です" \x -> void $ Ref.write (clampI 0 15 (truncI x)) rd.vol -- v
  | c == 40 = do -- ( (音量を下げる)
      n <- readUInt rd -- 省略は 1
      void $ Ref.modify (\v -> max 0 (v - maybe 1 truncI n)) rd.vol
  | c == 41 = do -- ) (音量を上げる)
      n <- readUInt rd
      void $ Ref.modify (\v -> min 15 (v + maybe 1 truncI n)) rd.vol
  | c == 64 = withNumber rd "'@' の後に音色番号が必要です" \x -> void $ Ref.write (truncI x) rd.patch -- @
  | c == 113 = withNumber rd "'q' の後に数字が必要です" \x -> void $ Ref.write (clampN 1.0 8.0 x) rd.q -- q
  | c == 112 = withNumber rd "'p' の後に数字が必要です" \x -> void $ Ref.write (clampI 0 127 (truncI x)) rd.pan -- p
  | c == 107 = do -- k
      n <- readInt rd
      case n of
        Nothing -> report rd "'k' の後に数字が必要です"
        Just x -> void $ Ref.write x rd.trans
  | otherwise = report rd ("不明なコマンド '" <> chr raw <> "'")

-- | 数字を読んで f に渡す (数字がなければ msg を記録する)
withNumber :: forall r. Reader r -> String -> (Number -> ST r Unit) -> ST r Unit
withNumber rd msg f = readUInt rd >>= case _ of
  Nothing -> report rd msg
  Just x -> f x

-- | 文字コード → ドラム番号 (drums の位置。無ければ -1)
drumIndexCode :: Int -> Int
drumIndexCode c = go 0
  where
  go k
    | k >= SCU.length drums = -1
    | codeAt k drums == c = k
    | otherwise = go (k + 1)

-- | テンポの区切り。同じ時刻のテンポは後のものが有効
makeTempoMap :: Array Tempo -> Array TempoSeg
makeTempoMap tempos =
  let
    sorted = sortWithImpl (\a b -> a.tick - b.tick) tempos
    list = case A.head sorted of
      Just t | t.tick <= 0.0 -> sorted
      _ -> A.cons { tick: 0.0, bpm: 120.0 } sorted
    step segs t =
      let
        segs' = case A.last segs of
          Just p | p.tick == t.tick -> fromMaybe [] (A.init segs)
          _ -> segs
        sec = case A.last segs' of
          Just p -> p.sec + (t.tick - p.tick) * p.spt
          Nothing -> 0.0
      in
        A.snoc segs' { tick: t.tick, sec, spt: 60.0 / (t.bpm * toN tpq), bpm: t.bpm }
  in
    foldl step [] list

-- | ティック → 秒。tick を含むテンポ区切りを探し、その区切りの開始秒に (経過ティック × 1 ティックの秒数) を足す
toSecWith :: Array TempoSeg -> Number -> Number
toSecWith segs tick =
  let
    seg = foldl (\acc s -> if s.tick <= tick then s else acc) (fromMaybe { tick: 0.0, sec: 0.0, spt: 60.0 / (120.0 * toN tpq), bpm: 120.0 } (A.head segs)) (A.drop 1 (takeWhileTick segs))
  in
    seg.sec + (tick - seg.tick) * seg.spt
  where
  -- 区切りは時刻順なので、tick 以前のものだけ
  takeWhileTick ss = A.takeWhile (\s -> s.tick <= tick) ss

-- | MML のテキストを曲にする (このモジュールの本体)。
-- | 1. トラックに分ける (splitTracks)。
-- | 2. トラックごとに、繰り返しを展開して 1 文字ずつ読み、音符・休符・コマンド (T テンポ、@ 音色、V 音量、O オクターブ、
-- |    L 長さ、タイ・スラー、和音、リズムなど) を、ティック単位の発音・消音イベントに変える。
-- | 3. テンポの区切りで、ティックを秒に直す。
-- | 4. 全トラックのイベントを時刻順に並べる。
-- | エラーは例外にせず errors に溜め、読める所までは曲にして返す
compile :: String -> Song
compile text = run do
  errors <- STA.new
  tempos <- STA.new
  let sp = splitTracks text
  for_ sp.errors \e -> STA.push e errors
  tracks <- STA.new
  voiceR <- Ref.new 0
  for_ (A.zip sp.names sp.srcs) \(name /\ src) -> do
    r <- compileTrack name src tempos errors
    case r of
      Left e -> void $ STA.push e errors
      Right t -> do
        let rhythm = name == rhythmName
        if rhythm then void $ STA.push { name, rhythm, notes: t.notes, endTick: t.endTick, lanes: t.lanes, voice: -1 } tracks
        else do
          -- トラックの同時発音数ぶんのボイスを割り当てる。足りなければ和音の上の音から削る
          voice <- Ref.read voiceR
          let avail = melodicVoices - voice
          tr <-
            if avail <= 0 then do
              _ <- STA.push ("トラック" <> name <> ": ボイスが足りないため鳴らせません (和音の音数を減らしてください)") errors
              pure { name, rhythm, notes: [], endTick: t.endTick, lanes: 0, voice }
            else if t.lanes > avail then do
              _ <- STA.push ("トラック" <> name <> ": ボイスが足りないため和音の上の音を省きます") errors
              pure { name, rhythm, notes: A.filter (\n -> n.lane < avail) t.notes, endTick: t.endTick, lanes: avail, voice }
            else pure { name, rhythm, notes: t.notes, endTick: t.endTick, lanes: t.lanes, voice }
          _ <- Ref.write (voice + tr.lanes) voiceR
          void $ STA.push tr tracks
  ts <- STA.freeze tracks
  tps <- STA.freeze tempos
  errs <- STA.freeze errors
  let
    segs = makeTempoMap tps
    toSec = toSecWith segs
    endTick = foldl (\m t -> max m t.endTick) 0.0 ts
    evs = do
      t <- ts
      n <- t.notes
      if n.drum >= 0 then
        let v = drumVoiceBase + drumVoice n.drum
        in
          [ { time: toSec n.tick, on: true, v, note: -1, drum: n.drum, gain: n.gain, pan: 64, patch: 0, track: t.name }
          , { time: toSec (n.tick + n.gate), on: false, v, note: -1, drum: n.drum, gain: 0.0, pan: 64, patch: 0, track: t.name }
          ]
      else
        let v = t.voice + n.lane
        in
          [ { time: toSec n.tick, on: true, v, note: n.note, drum: -1, gain: n.gain, pan: n.pan, patch: n.patch, track: t.name }
          , { time: toSec (n.tick + n.gate), on: false, v, note: n.note, drum: -1, gain: 0.0, pan: n.pan, patch: n.patch, track: t.name }
          ]
    events = sortWithImpl (\a b -> if a.time /= b.time then a.time - b.time else (if a.on then 1.0 else 0.0) - (if b.on then 1.0 else 0.0)) evs
  pure
    { tracks: ts
    , events
    , duration: toSec endTick
    , bpm: maybe120 (A.head segs)
    , errors: errs
    , tempos: map (\g -> { tick: g.tick, bpm: g.bpm }) segs
    , endTick
    , segs
    }
  where
  maybe120 = case _ of
    Just s -> s.bpm
    Nothing -> 120.0
