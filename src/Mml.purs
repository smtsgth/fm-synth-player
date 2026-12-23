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
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (pow)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (match, split, replace, test) as Re
import Data.String.Regex.Flags (noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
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
  let len = S.length src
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
                count = if digits > 0 then fromMaybe 2 (Int.fromString (S.take digits (S.drop j src))) else 2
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
                t <- Ref.modify (_ + S.length o') totalR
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
          _ <- Ref.modify (_ <> S.take (j - i) (S.drop i src)) cur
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

-- | [ ] : 以外の文字が続くところまで (S.take/drop は UTF-16 単位なので codeAt と同じ)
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

compileBody
  :: forall r
   . String
  -> String
  -> STA.STArray r Tempo
  -> STA.STArray r String
  -> ST r { notes :: Array Note, endTick :: Number, lanes :: Int }
compileBody name s tempos errors = do
  let slen = S.length s
  notes <- STA.new
  iR <- Ref.new 0
  tickR <- Ref.new 0.0
  octR <- Ref.new 4
  lenR <- Ref.new (whole / 4.0)
  volR <- Ref.new 12
  patchR <- Ref.new 0
  panR <- Ref.new 64
  qR <- Ref.new 7.0
  transR <- Ref.new 0
  errCount <- Ref.new 0
  let
    at i = codeAt i s
    cur = at <$> Ref.read iR
    adv n = void $ Ref.modify (_ + n) iR
    err msg = do
      n <- Ref.modify (_ + 1) errCount
      when (n <= 5) $ void $ STA.push ("トラック" <> name <> ": " <> msg) errors

    -- /\d+(\.\d+)?/
    readUInt = do
      i <- Ref.read iR
      let d = countDigits s i
      if d == 0 then pure Nothing
      else do
        let
          j = i + d
          frac = if at j == cDot && isDigit (at (j + 1)) then 1 + countDigits s (j + 1) else 0
          e = j + frac
        _ <- Ref.write e iR
        pure (parseNum (S.take (e - i) (S.drop i s)))

    -- /[+-]?\d+/
    readInt = do
      i <- Ref.read iR
      let
        sign = at i
        st = if sign == cPlus || sign == cMinus then i + 1 else i
        d = countDigits s st
      if d == 0 then pure Nothing
      else do
        _ <- Ref.write (st + d) iR
        let n = fromMaybe 0 (Int.fromString (S.take (st + d - st) (S.drop st s)))
        pure (Just (if sign == cMinus then -n else n))

    skipWs = do
      i <- Ref.read iR
      let go j = if j < slen && (isWs (at j) || at j == cBar) then go (j + 1) else j
      void $ Ref.write (go i) iR

    -- 音長: 数字 (n 分音符) / %数字 (ティック) / 省略時は既定値。続く '.' は付点
    readLength def = do
      c <- cur
      t0 <-
        if c == cPct then do
          adv 1
          n <- readUInt
          pure (fromMaybe def n)
        else do
          n <- readUInt
          case n of
            Nothing -> pure def
            Just x | x <= 0.0 -> err "音長 0 は使えません" *> pure def
            Just x -> pure (whole / x)
      tR <- Ref.new t0
      dR <- Ref.new t0
      while ((_ == cDot) <$> cur) do
        adv 1
        d <- Ref.modify (_ / 2.0) dR
        void $ Ref.modify (_ + d) tR
      Ref.read tR

    readPitch letter = do
      semi <- Ref.new (noteOff letter)
      let
        loop = do
          c <- cur
          if c == cPlus || c == cSharp then adv 1 *> void (Ref.modify (_ + 1) semi) *> loop
          else if c == cMinus then adv 1 *> void (Ref.modify (_ - 1) semi) *> loop
          else pure unit
      loop
      o <- Ref.read octR
      tr <- Ref.read transR
      sm <- Ref.read semi
      pure ((o + 1) * 12 + sm + tr)

    -- ' の直後から閉じ ' までを読んで音程の配列 (低い順) を返す。中のオクターブ指定は和音の中だけ
    readChord = do
      saveOct <- Ref.read octR
      out <- Ref.new []
      let
        loop = do
          i <- Ref.read iR
          if i < slen && at i /= cQuote then do
            let ch = lower (at i)
            adv 1
            if isWs ch then loop
            else if noteOff ch >= 0 then do
              m <- readPitch ch
              void $ Ref.modify (\xs -> if A.elem m xs then xs else A.snoc xs m) out
              void readUInt
              loop
            else if ch == cGt then Ref.modify (\o -> min 8 (o + 1)) octR *> loop
            else if ch == cLt then Ref.modify (\o -> max 0 (o - 1)) octR *> loop
            else if ch == 111 then do
              n <- readUInt
              for_ n \x -> Ref.write (clampI 0 8 (truncI x)) octR
              loop
            else do
              err ("和音の中では使えない文字 '" <> chr ch <> "' があります")
              loop
          else pure unit
      loop
      c <- cur
      if c /= cQuote then do
        err "和音の ' が閉じられていません"
        _ <- Ref.write saveOct octR
        pure Nothing
      else do
        adv 1
        _ <- Ref.write saveOct octR
        xs <- Ref.read out
        if A.null xs then pure Nothing
        else do
          let sorted = A.sort xs
          if A.length sorted > maxChord then do
            err ("和音は " <> show maxChord <> " 音までです")
            pure (Just (A.take maxChord sorted))
          else pure (Just sorted)

    isLenStart c = isDigit c || c == cPct || c == cDot

    -- タイ / スラーの '&' '^' を読む準備: 空白を飛ばして & があれば true (なければ位置を戻す)
    tieMark = do
      save <- Ref.read iR
      skipWs
      c <- cur
      if c /= cAmp && c /= cHat then Ref.write save iR *> pure false
      else adv 1 *> skipWs *> pure true

    rhythm = name == rhythmName

    pushNote n = void $ STA.push n notes

  while ((_ < slen) <$> Ref.read iR) do
    i <- Ref.read iR
    let
      raw = at i
      c = lower raw
    if isWs c || c == cBar then adv 1
    else if rhythm && isUpper raw then do
      -- ドラム: 続けて書いた大文字は同時に鳴らし、その後の音長だけ進む
      hits <- Ref.new []
      while ((\j -> j < slen && isUpper (at j)) <$> Ref.read iR) do
        j <- Ref.read iR
        let k = drumIndexCode (at j)
        if k < 0 then err ("不明なドラム '" <> chr (at j) <> "' (使えるのは " <> S.joinWith " " (map SCU.singleton (SCU.toCharArray drums)) <> ")")
        else void $ Ref.modify (\xs -> if A.elem k xs then xs else A.snoc xs k) hits
        adv 1
      len <- Ref.read lenR
      dur <- readLength len
      vol <- Ref.read volR
      tick <- Ref.read tickR
      hs <- Ref.read hits
      when (vol > 0) $ for_ hs \k ->
        pushNote { tick, gate: dur, len: dur, note: -1, drum: k, gain: volToGain vol, vol, patch: 0, pan: 64, legato: false, lane: 0 }
      void $ Ref.write (tick + dur) tickR
    else do
      adv 1
      len <- Ref.read lenR
      if rhythm && noteOff c >= 0 then do
        err ("リズムトラックでは音符 '" <> chr raw <> "' は使えません (ドラムは大文字)")
        void $ readLength len
      else if noteOff c >= 0 then do
        midi <- readPitch c
        d0 <- readLength len
        durR <- Ref.new d0
        legR <- Ref.new false
        -- タイ / スラー: '&' の後が音長ならタイ、同じ音ならタイ、違う音ならスラー (レガート)
        goR <- Ref.new true
        while (Ref.read goR) do
          ok <- tieMark
          if not ok then void $ Ref.write false goR
          else do
            nc <- lower <$> cur
            if isLenStart nc then do
              d <- readLength len
              void $ Ref.modify (_ + d) durR
            else if noteOff nc >= 0 then do
              back <- Ref.read iR
              adv 1
              m2 <- readPitch nc
              if m2 == midi then do
                d <- readLength len
                void $ Ref.modify (_ + d) durR
              else do
                _ <- Ref.write back iR
                _ <- Ref.write true legR
                void $ Ref.write false goR
            else void $ Ref.write false goR
        dur <- Ref.read durR
        legato <- Ref.read legR
        vol <- Ref.read volR
        tick <- Ref.read tickR
        q <- Ref.read qR
        patch <- Ref.read patchR
        pan <- Ref.read panR
        if vol > 0 && midi >= 0 && midi < 128 then do
          let gate = if legato then dur else max 1.0 ((dur * q) / 8.0)
          pushNote { tick, gate, len: dur, note: midi, drum: -1, gain: volToGain vol, vol, patch, pan, legato, lane: 0 }
        else when (midi < 0 || midi >= 128) $ err ("音域外の音があります (" <> show midi <> ")")
        void $ Ref.write (tick + dur) tickR
      else if c == cQuote then do
        if rhythm then do
          err "リズムトラックでは和音 ' ' は使えません"
          while ((\j -> j < slen && at j /= cQuote) <$> Ref.read iR) (adv 1)
          adv 1
        else do
          mp <- readChord
          case mp of
            Nothing -> pure unit
            Just pitches -> do
              d0 <- readLength len
              durR <- Ref.new d0
              goR <- Ref.new true
              -- タイ: &長さ / &'同じ和音'
              while (Ref.read goR) do
                ok <- tieMark
                if not ok then void $ Ref.write false goR
                else do
                  nc <- cur
                  if isLenStart nc then do
                    d <- readLength len
                    void $ Ref.modify (_ + d) durR
                  else if nc == cQuote then do
                    back <- Ref.read iR
                    adv 1
                    p2 <- readChord
                    if p2 == Just pitches then do
                      d <- readLength len
                      void $ Ref.modify (_ + d) durR
                    else do
                      _ <- Ref.write back iR
                      void $ Ref.write false goR
                  else void $ Ref.write false goR
              dur <- Ref.read durR
              vol <- Ref.read volR
              tick <- Ref.read tickR
              q <- Ref.read qR
              patch <- Ref.read patchR
              pan <- Ref.read panR
              when (vol > 0) $ for_ (A.mapWithIndex (\lane m -> { lane, m }) pitches) \{ lane, m: midi } ->
                if midi < 0 || midi >= 128 then err ("音域外の音があります (" <> show midi <> ")")
                else pushNote { tick, gate: max 1.0 ((dur * q) / 8.0), len: dur, note: midi, drum: -1, gain: volToGain vol, vol, patch, pan, legato: false, lane }
              void $ Ref.write (tick + dur) tickR
      else if c == 114 then do -- r
        d <- readLength len
        _ <- Ref.modify (_ + d) tickR
        goR <- Ref.new true
        while (Ref.read goR) do
          save <- Ref.read iR
          skipWs
          j <- Ref.read iR
          if (at j == cAmp || at j == cHat) && isLenStart (at (j + 1)) then do
            adv 1
            d2 <- readLength len
            void $ Ref.modify (_ + d2) tickR
          else do
            _ <- Ref.write save iR
            void $ Ref.write false goR
      else if c == 111 then do -- o
        n <- readUInt
        case n of
          Nothing -> err "'o' の後に数字が必要です"
          Just x -> void $ Ref.write (clampI 0 8 (truncI x)) octR
      else if c == cGt then void $ Ref.modify (\o -> min 8 (o + 1)) octR
      else if c == cLt then void $ Ref.modify (\o -> max 0 (o - 1)) octR
      else if c == 108 then do -- l
        nc <- cur
        if not (isDigit nc || nc == cPct) then err "'l' の後に音長が必要です"
        else do
          l <- readLength len
          void $ Ref.write l lenR
      else if c == 116 then do -- t
        n <- readUInt
        tick <- Ref.read tickR
        case n of
          Nothing -> err "'t' の後にテンポが必要です"
          Just x -> void $ STA.push { tick, bpm: clampN 20.0 400.0 x } tempos
      else if c == 118 then do -- v
        n <- readUInt
        case n of
          Nothing -> err "'v' の後に数字が必要です"
          Just x -> void $ Ref.write (clampI 0 15 (truncI x)) volR
      else if c == 40 then do -- (
        n <- readUInt
        void $ Ref.modify (\v -> max 0 (v - maybe1 n)) volR
      else if c == 41 then do -- )
        n <- readUInt
        void $ Ref.modify (\v -> min 15 (v + maybe1 n)) volR
      else if c == 64 then do -- @
        n <- readUInt
        case n of
          Nothing -> err "'@' の後に音色番号が必要です"
          Just x -> void $ Ref.write (truncI x) patchR
      else if c == 113 then do -- q
        n <- readUInt
        case n of
          Nothing -> err "'q' の後に数字が必要です"
          Just x -> void $ Ref.write (clampN 1.0 8.0 x) qR
      else if c == 112 then do -- p
        n <- readUInt
        case n of
          Nothing -> err "'p' の後に数字が必要です"
          Just x -> void $ Ref.write (clampI 0 127 (truncI x)) panR
      else if c == 107 then do -- k
        n <- readInt
        case n of
          Nothing -> err "'k' の後に数字が必要です"
          Just x -> void $ Ref.write x transR
      else err ("不明なコマンド '" <> chr raw <> "'")
  ns <- STA.freeze notes
  endTick <- Ref.read tickR
  pure { notes: ns, endTick, lanes: foldl (\m n -> max m (n.lane + 1)) 1 ns }
  where
  maybe1 n = case n of
    Nothing -> 1
    Just x -> truncI x

-- | 文字コード → ドラム番号 (drums の位置。無ければ -1)
drumIndexCode :: Int -> Int
drumIndexCode c = go 0
  where
  go k
    | k >= S.length drums = -1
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
