-- | スタンダード MIDI ファイル (SMF) の読み込み・書き出し
-- |
-- | parse bytes          → { format, division, tracks }
-- | toScore bytes opts   → { score, warnings }   楽譜モデル (Score.Model) に変換
-- | fromMML text gmOf    → { bytes, errors }     (SMF フォーマット 1、分解能 48)
-- |
-- | 読み込み時の変換
-- |   - 時刻は 4 分音符 = 48 ティックに直し、32 分音符 (6) か 16 分 3 連符 (8) の近い方に寄せる
-- |   - チャンネルごとに音を「同時に始まり同じ長さの音 = 和音」にまとめ、重なる音は別パートに分ける
-- |   - チャンネル 10 はリズムパート (GM のドラム番号を B S H … に対応づけ)
-- |   - プログラムチェンジ = 音色番号 (@0〜@127 は GM の並び)、ベロシティ・CC7・CC11 = 音量、CC10 = パン
module Midi
  ( MidiEvent
  , MidiFile
  , parse
  , toScore
  , fromMML
  , drumToGM
  , gmToDrum
  ) where

import Prelude

import Control.Monad.ST (run, while)
import Control.Monad.ST.Ref as Ref
import Data.Array as A
import Data.Array.ST as STA
import Data.Either (Either(..))
import Data.Foldable (foldl, minimum)
import Data.Int as Int
import Data.Int.Bits ((.&.), (.|.), shl, shr, zshr)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as N
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (match) as Re
import Data.String.Regex.Flags (multiline) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Data.Array.NonEmpty as NEA
import Data.Tuple (Tuple(..))
import Mml as Mml
import Score.Model as SM
import Util (clampI, clampN, fromCharCodes, sortWithImpl, toN, truncI, utf8Bytes)


-- | MML と同じ 1 四分音符あたりのティック数 (Number 版)
tpq :: Number
tpq = toN Mml.tpq

-- | ドラム (MML のリズムトラックの文字) → GM のドラム番号
drumToGM :: Char -> Int
drumToGM c = case c of
  'B' -> 36
  'S' -> 38
  'H' -> 42
  'O' -> 46
  'C' -> 49
  'Y' -> 51
  'T' -> 50
  'M' -> 47
  'L' -> 45
  'P' -> 39
  'W' -> 37
  'K' -> 56
  'F' -> 41
  'G' -> 62
  'U' -> 64
  'N' -> 54
  'X' -> 70
  'Q' -> 75
  _ -> 38

-- | GM のドラム番号 → ドラムの文字 (対応がなければ Nothing)
gmToDrum :: Int -> Maybe Char
gmToDrum n = Map.lookup n table
  where
  table = Map.fromFoldable
    [ Tuple 35 'B', Tuple 36 'B', Tuple 37 'W', Tuple 38 'S', Tuple 39 'P', Tuple 40 'S', Tuple 41 'F', Tuple 42 'H', Tuple 43 'F', Tuple 44 'H', Tuple 45 'L', Tuple 46 'O', Tuple 47 'M', Tuple 48 'T'
    , Tuple 49 'C', Tuple 50 'T', Tuple 51 'Y', Tuple 52 'C', Tuple 53 'Y', Tuple 54 'N', Tuple 55 'C', Tuple 56 'K', Tuple 57 'C', Tuple 58 'Q', Tuple 59 'Y', Tuple 60 'G', Tuple 61 'U'
    , Tuple 62 'G', Tuple 63 'G', Tuple 64 'U', Tuple 65 'T', Tuple 66 'L', Tuple 67 'K', Tuple 68 'K', Tuple 69 'X', Tuple 70 'X', Tuple 71 'Q', Tuple 72 'Q', Tuple 73 'X', Tuple 74 'X'
    , Tuple 75 'Q', Tuple 76 'Q', Tuple 77 'Q', Tuple 78 'G', Tuple 79 'U', Tuple 80 'K', Tuple 81 'K', Tuple 82 'X', Tuple 27 'S', Tuple 28 'S', Tuple 29 'P', Tuple 30 'P', Tuple 31 'W'
    , Tuple 32 'W', Tuple 33 'W', Tuple 34 'K'
    ]

-- | kind: "meta" / "on" / "off" / "cc" / "program"
type MidiEvent =
  { tick :: Int, kind :: String, ch :: Int, a :: Int, b :: Int, meta :: Int, dat :: Array Int }

type MidiFile = { format :: Int, division :: Int, tracks :: Array (Array MidiEvent) }

-- ================================================================== 読み込み
parse :: Array Int -> Either String MidiFile
parse d = run do
  pR <- Ref.new 0
  errR <- Ref.new Nothing
  let
    len = A.length d
    byte i = fromMaybe 0 (A.index d i)
    fail msg = do
      e <- Ref.read errR
      when (e == Nothing) $ void $ Ref.write (Just msg) errR
    ok = (_ == Nothing) <$> Ref.read errR
    need n = do
      p <- Ref.read pR
      when (p + n > len) $ fail "ファイルが途中で終わっています"
    u8 = do
      need 1
      p <- Ref.read pR
      _ <- Ref.write (p + 1) pR
      pure (byte p)
    u16 = do
      need 2
      p <- Ref.read pR
      _ <- Ref.write (p + 2) pR
      pure (shl (byte p) 8 .|. byte (p + 1))
    u32at p = (shl (byte p) 24 .|. shl (byte (p + 1)) 16 .|. shl (byte (p + 2)) 8 .|. byte (p + 3)) `zshr` 0
    u32 = do
      need 4
      p <- Ref.read pR
      _ <- Ref.write (p + 4) pR
      pure (u32at p)
    tagAt p = fromCharCodes (map byte [ p, p + 1, p + 2, p + 3 ])
    tag = do
      need 4
      p <- Ref.read pR
      _ <- Ref.write (p + 4) pR
      pure (tagAt p)
    vlq = do
      vR <- Ref.new 0
      iR <- Ref.new 0
      doneR <- Ref.new false
      while ((\i dn -> i < 4 && not dn) <$> Ref.read iR <*> Ref.read doneR) do
        b <- u8
        _ <- Ref.modify (\v -> shl v 7 .|. (b .&. 0x7f)) vR
        _ <- Ref.modify (_ + 1) iR
        when (b .&. 0x80 == 0) $ void $ Ref.write true doneR
      Ref.read vR
  -- RIFF でくるまれた RMID にも対応
  t0 <- tag
  if t0 == "RIFF" then do
    _ <- Ref.write 12 pR
    goR <- Ref.new true
    while ((\p g -> g && p + 8 <= len) <$> Ref.read pR <*> Ref.read goR) do
      p <- Ref.read pR
      let
        id = tagAt p
        l = byte (p + 4) .|. shl (byte (p + 5)) 8 .|. shl (byte (p + 6)) 16 .|. shl (byte (p + 7)) 24
      _ <- Ref.write (p + 8) pR
      if id == "data" then void $ Ref.write false goR
      else void $ Ref.modify (_ + (l + (l .&. 1))) pR
  else void $ Ref.write 0 pR
  okHead <- ok
  th <- tag
  if not okHead || th /= "MThd" then pure (Left "MIDI ファイルではありません (MThd がありません)")
  else do
    hlen <- u32
    hstart <- Ref.read pR
    format <- u16
    ntrks <- u16
    division <- u16
    _ <- Ref.write (hstart + hlen) pR
    if division .&. 0x8000 /= 0 then pure (Left "SMPTE 形式の時間単位には対応していません")
    else do
      tracks <- STA.new
      tR <- Ref.new 0
      while ((\t p e -> t < ntrks && p + 8 <= len && e == Nothing) <$> Ref.read tR <*> Ref.read pR <*> Ref.read errR) do
        id <- tag
        l <- u32
        p0 <- Ref.read pR
        let end = min len (p0 + l)
        if id /= "MTrk" then void $ Ref.write end pR
        else do
          evs <- STA.new
          tickR <- Ref.new 0
          runningR <- Ref.new 0
          stopR <- Ref.new false
          while ((\p s e -> p < end && not s && e == Nothing) <$> Ref.read pR <*> Ref.read stopR <*> Ref.read errR) do
            dt <- vlq
            tick <- Ref.modify (_ + dt) tickR
            p <- Ref.read pR
            let st0 = byte p
            st <-
              if st0 .&. 0x80 /= 0 then do
                _ <- Ref.write (p + 1) pR
                when (st0 < 0xf0) $ void $ Ref.write st0 runningR
                pure st0
              else Ref.read runningR
            if st == 0xff then do
              typ <- u8
              l2 <- vlq
              need l2
              q <- Ref.read pR
              _ <- Ref.write (q + l2) pR
              _ <- STA.push { tick, kind: "meta", ch: 0, a: 0, b: 0, meta: typ, dat: A.slice q (q + l2) d } evs
              when (typ == 0x2f) $ void $ Ref.write true stopR
            else if st == 0xf0 || st == 0xf7 then do
              l2 <- vlq
              void $ Ref.modify (_ + l2) pR
            else do
              let
                hi = st .&. 0xf0
                ch = st .&. 0x0f
              if hi == 0 then fail "MIDI データが壊れています"
              else do
                a <- u8
                b <- if hi == 0xc0 || hi == 0xd0 then pure 0 else u8
                let ev kind = { tick, kind, ch, a, b, meta: 0, dat: [] }
                if hi == 0x90 && b > 0 then void $ STA.push (ev "on") evs
                else if hi == 0x80 || hi == 0x90 then void $ STA.push (ev "off") evs
                else if hi == 0xb0 then void $ STA.push (ev "cc") evs
                else if hi == 0xc0 then void $ STA.push (ev "program") evs
                else pure unit
          _ <- Ref.write end pR
          es <- STA.freeze evs
          _ <- STA.push es tracks
          void $ Ref.modify (_ + 1) tR
      e <- Ref.read errR
      case e of
        Just msg -> pure (Left msg)
        Nothing -> do
          ts <- STA.freeze tracks
          pure (Right { format, division, tracks: ts })

-- | 時刻を 4 分音符 = 48 に直して、6 (32 分) か 8 (16 分 3 連) の格子の近い方に寄せる
snap :: Number -> Number
snap t =
  let
    a = N.round (t / 6.0) * 6.0
    b = N.round (t / 8.0) * 8.0
  in
    if N.abs (b - t) < N.abs (a - t) - 0.01 then b else a

-- | 音の長さをきれいな音価に丸めるときの候補 (ティック。全音符 192〜64 分音符、付点、3 連符など)
niceLens :: Array Number
niceLens = [ 192.0, 96.0, 48.0, 24.0, 12.0, 6.0, 144.0, 72.0, 36.0, 18.0, 9.0, 64.0, 32.0, 16.0, 8.0, 288.0, 384.0 ]

-- | MIDI の値 (ベロシティ・CC7・CC11, 0〜127) → dB。127 を 0 dB とし、40 log10 の二乗則に近い曲線で、0 は -96 dB
dbOf :: Number -> Number
dbOf x = if x <= 0.0 then -96.0 else 40.0 * (N.log (x / 127.0) / N.ln10)

-- | ベロシティ・チャンネル音量 (CC7)・エクスプレッション (CC11) を足し合わせて MML の音量 (1〜15) にする。
-- | MML の音量は 1 段が約 2 dB なので、dB の和を 2 で割る
volOf :: Int -> Int -> Int -> Int
volOf vel cc7 cc11 = clampI 1 15 (truncI (N.round (15.0 + (dbOf (toN vel) + dbOf (toN cc7) + dbOf (toN cc11)) / 2.0)))

-- | パート名を n 個作る (A, B, … Z, 続いて A1 …)
partNames :: Int -> Array String
partNames n = A.take n do
  k <- A.range 0 9
  c <- A.range 0 25
  let l = fromCharCodes [ 65 + c ]
  if l == "R" then [] else [ if k > 0 then l <> show (k + 1) else l ]

-- | 配列の最頻値 (空なら def)。曲全体の拍子・テンポなどの代表値を選ぶのに使う
mostCommon :: Array Int -> Int -> Int
mostCommon arr def = (foldl step { m: Map.empty, best: def, bc: 0 } arr).best
  where
  step st v =
    let c = fromMaybe 0 (Map.lookup v st.m) + 1
    in if c > st.bc then { m: Map.insert v c st.m, best: v, bc: c } else st { m = Map.insert v c st.m }

type RawNote = { start :: Number, end :: Number, ch :: Int, note :: Int, vel :: Int, program :: Int, vol :: Int, pan :: Int, track :: Int, k :: Int }

type QNote = { tick :: Number, len :: Number, note :: Int, vol :: Int, patch :: Int, pan :: Int }

-- | SMF (標準 MIDI ファイル) のバイト列を楽譜モデルに変換する。
-- | トラック・チャンネルを MML のパートに振り分け、休符やタイを入れて、長さを niceLens に丸める。
-- | 失敗したら Left (理由)、成功したら楽譜と警告 (パート数の超過など) を返す
toScore :: Array Int -> { maxParts :: Int, keepLeadingRest :: Boolean } -> Either String { score :: SM.Score, warnings :: Array String }
toScore buf opts = case parse buf of
  Left e -> Left e
  Right mf -> convert mf
  where
  convert mf =
    let
      scale = tpq / toN (if mf.division == 0 then 480 else mf.division)
      all = sortWithImpl (\x y -> if x.e.tick /= y.e.tick then toN (x.e.tick - y.e.tick) else if x.track /= y.track then toN (x.track - y.track) else toN (x.k - y.k))
        (A.concat (A.mapWithIndex (\ti evs -> A.mapWithIndex (\k e -> { e, track: ti, k }) evs) mf.tracks))
      -- 全トラックのイベントを時刻順に処理する (コントロールチェンジが他のトラックにあることもある)
      st0 = { tempos: [], meters: [], keys: [], notes: [], open: Map.empty, chs: A.replicate 16 { program: 0, cc7: 100, cc11: 127, pan: 64 } }
      step acc0 { e, track } =
        let
          t = toN e.tick * scale
          cs = fromMaybe { program: 0, cc7: 100, cc11: 127, pan: 64 } (A.index acc0.chs e.ch)
          setCs c = acc0 { chs = fromMaybe acc0.chs (A.updateAt e.ch c acc0.chs) }
        in
          case e.kind of
            "meta"
              | e.meta == 0x51 && A.length e.dat >= 3 ->
                  let us = shl (byteAt e.dat 0) 16 .|. shl (byteAt e.dat 1) 8 .|. byteAt e.dat 2
                  in if us > 0 then acc0 { tempos = A.snoc acc0.tempos { tick: snap t, bpm: clampN 20.0 400.0 (N.round ((60.0e6 / toN us) * 100.0) / 100.0) } } else acc0
              | e.meta == 0x58 && A.length e.dat >= 2 -> acc0 { meters = A.snoc acc0.meters { tick: t, n: byteAt e.dat 0, d: truncI (N.pow 2.0 (toN (byteAt e.dat 1))) } }
              | e.meta == 0x59 && A.length e.dat >= 1 -> acc0 { keys = A.snoc acc0.keys { tick: t, sf: shr (shl (byteAt e.dat 0) 24) 24 } }
              | otherwise -> acc0
            "program" -> setCs cs { program = e.a }
            "cc"
              | e.a == 7 -> setCs cs { cc7 = e.b }
              | e.a == 11 -> setCs cs { cc11 = e.b }
              | e.a == 10 -> setCs cs { pan = e.b }
              | otherwise -> acc0
            "on" ->
              let
                idx = A.length acc0.notes
                n = { start: t, end: -1.0, ch: e.ch, note: e.a, vel: e.b, program: cs.program, vol: volOf e.b cs.cc7 cs.cc11, pan: cs.pan, track, k: idx }
                nkey = e.ch * 128 + e.a
              in
                acc0 { notes = A.snoc acc0.notes n, open = Map.insert nkey (A.snoc (fromMaybe [] (Map.lookup nkey acc0.open)) idx) acc0.open }
            "off" ->
              let nkey = e.ch * 128 + e.a
              in case Map.lookup nkey acc0.open >>= A.uncons of
                Just { head: idx, tail } -> acc0 { notes = fromMaybe acc0.notes (A.modifyAt idx (_ { end = t }) acc0.notes), open = Map.insert nkey tail acc0.open }
                Nothing -> acc0
            _ -> acc0
      st = foldl step st0 all
      notes = map (\n -> if n.end < 0.0 then n { end = n.start + tpq } else n) st.notes
      lastTick = foldl (\m n -> max m n.end) 0.0 notes
      -- 拍子・調
      m0 = A.find (\m -> m.tick < tpq) st.meters
      meter = case m0 of
        Just m | A.elem m.d [ 1, 2, 4, 8, 16 ] && m.n >= 1 && m.n <= 32 -> { num: m.n, den: m.d }
        _ -> { num: 4, den: 4 }
      w1 = if A.any (\m -> m.tick >= tpq && (m.n /= meter.num || m.d /= meter.den)) st.meters then [ "途中の拍子の変更は無視しました" ] else []
      key = (\k -> clampI (-7) 7 k.sf) <$> A.find (\k -> k.tick < tpq) st.keys
      -- グループ (トラック × チャンネル) ごとに処理 (最初に出てきた順のあと、最初の音の時刻順)
      groupKeys = A.nub (map (\n -> Tuple n.track n.ch) notes)
      groups = map (\gk -> A.filter (\n -> Tuple n.track n.ch == gk) notes) groupKeys
      order = sortWithImpl (\x y -> start0 x - start0 y) groups
      start0 g = fromMaybe 0.0 (_.start <$> A.head g)
      -- リズムとメロディのレーン
      proc acc list0 =
        let
          list = sortWithImpl (\x y -> if x.start /= y.start then x.start - y.start else toN (x.note - y.note)) list0
          ch = fromMaybe 0 (_.ch <$> A.head list)
        in
          if ch == 9 then
            let
              hits = A.mapMaybe (\n -> case gmToDrum n.note of
                Nothing -> Nothing
                Just k ->
                  let s = snap n.start
                      e = max (s + 6.0) (snap n.end)
                  in Just { tick: s, len: min (e - s) tpq, drum: Mml.drumIndex k, vol: n.vol }) list
            in
              acc { rhythm = Just (fromMaybe [] acc.rhythm <> hits), droppedDrums = acc.droppedDrums + A.length list - A.length hits }
          else acc { lanes = acc.lanes <> melodicLanes list }
      res = foldl proc { rhythm: Nothing, droppedDrums: 0, lanes: [] } order
      -- パートが多すぎるときは音の少ないものから落とす
      keep0 = A.mapWithIndex (\i ns -> { ns, i }) res.lanes
      keepR =
        if A.length keep0 > opts.maxParts then
          let sorted = sortWithImpl (\x y -> toN (A.length y.ns - A.length x.ns)) keep0
          in { keep: sortWithImpl (\x y -> toN (x.i - y.i)) (A.take opts.maxParts sorted), dropped: foldl (\m x -> m + A.length x.ns) 0 (A.drop opts.maxParts sorted) }
        else { keep: keep0, dropped: 0 }
      names = partNames (A.length keepR.keep)
      melParts = A.mapWithIndex (\i { ns } -> mkPart (fromMaybe "A" (A.index names i)) ns) keepR.keep
      rhythmPart = res.rhythm <#> \hits ->
        let
          vol = mostCommon (map _.vol hits) 12
          near = toN (A.length (A.filter (\n -> absI (n.vol - vol) <= 1) hits)) / toN (max 1 (A.length hits))
          p0 = SM.newPart "R" true 0
        in
          p0 { vol = vol, notes = map (\h -> (SM.mkNote h.tick h.len (-1) h.drum) { vol = if near >= 0.9 || h.vol == vol then -1 else h.vol }) hits }
      parts = melParts <> A.fromFoldable rhythmPart
      w2 = (if keepR.dropped > 0 then [ "パートが " <> show opts.maxParts <> " を超えたため " <> show keepR.dropped <> " 音を省きました" ] else [])
        <> (if res.droppedDrums > 0 then [ "対応するドラムのない打楽器 " <> show res.droppedDrums <> " 音を省きました" ] else [])
      bar = SM.barTicksOf meter
      -- 先頭の音のない小節 (音色設定などのための準備の小節) を詰める
      firstTick = minimum (A.mapMaybe (\p -> _.tick <$> A.head p.notes) parts)
      shift = case firstTick of
        Just ft | not opts.keepLeadingRest -> N.floor (ft / bar) * bar
        _ -> 0.0
      parts' = if shift > 0.0 then map (\p -> p { notes = map (\n -> n { tick = n.tick - shift }) p.notes }) parts else parts
      w3 = if shift > 0.0 then [ "先頭の音のない " <> show (truncI (shift / bar)) <> " 小節を詰めました" ] else []
      endTick = max bar (N.ceil ((snap lastTick - shift) / bar) * bar)
      -- テンポ: 詰めた位置で効いているものを先頭に置き、曲の終わりより後ろのものは捨てる
      tp = sortWithImpl (\x y -> x.tick - y.tick) st.tempos
      startBpm = foldl (\b t -> if t.tick <= shift then t.bpm else b) 120.0 tp
      tmap = foldl (\m t -> if t.tick > shift && t.tick - shift < endTick then Map.insert (t.tick - shift) t.bpm m else m) (Map.singleton 0.0 startBpm) tp
      tempos = map (\(Tuple tick bpm) -> { tick, bpm }) (Map.toUnfoldable tmap)
    in
      if A.null parts then Left "音符がありません"
      else Right
        { score: SM.renumber { meter, key, tempos, endTick, parts: parts' }
        , warnings: w1 <> w2 <> w3
        }
  byteAt xs i = fromMaybe 0 (A.index xs i)
  absI x = if x < 0 then -x else x

  mkPart name ns =
    let
      vol = mostCommon (map _.vol ns) 12
      patch = mostCommon (map _.patch ns) 0
      pan = mostCommon (map _.pan ns) 64
      -- 強弱の細かい揺れは消す (ほとんどの音が既定値の ±1 なら全部そろえる)
      near = toN (A.length (A.filter (\n -> absI (n.vol - vol) <= 1) ns)) / toN (A.length ns)
      p0 = SM.newPart name false patch
    in
      p0
        { vol = vol
        , pan = pan
        , notes = ns <#> \n ->
            (SM.mkNote n.tick n.len (clampI 12 119 n.note) (-1))
              { vol = if near < 0.9 && n.vol /= vol then n.vol else -1
              , patch = if n.patch /= patch then n.patch else -1
              , pan = if n.pan /= pan then n.pan else -1
              }
        }

-- | チャンネル 1 つ分の音を、和音 (同時に始まり同じ長さ) ごとにまとめ、重なる音は別のレーンへ
melodicLanes :: Array RawNote -> Array (Array QNote)
melodicLanes list =
  let
    starts = A.sort (A.nub (map (\n -> snap n.start) list))
    -- 音の長さを決める: 次の音の始まりまでの隙間が小さければ詰める (スタッカート気味の演奏データを読みやすくする)
    q = list <#> \n ->
      let
        s = snap n.start
        raw = max 1.0 (n.end - n.start)
        e0 = max (s + 6.0) (snap n.end)
        nx = A.find (_ > s) starts
        e = case nx of
          Just x | e0 < x && x - e0 <= max 12.0 ((x - s) * 0.25) -> x
          _ ->
            -- 演奏データは楽譜の音価より短いことが多いので、単純な音価 (付点なし → 付点 → 3 連) のうち
            -- 実際の長さの 6 割〜1 倍に収まり、次の音にかからない最初のものに寄せる
            case A.find (\l -> raw / l >= 0.6 && raw / l <= 1.05 && (case nx of
                Nothing -> true
                Just x -> s + l <= x)) niceLens of
              Just c -> s + c
              Nothing -> e0
      in
        { tick: s, len: e - s, note: n.note, vol: n.vol, patch: n.program, pan: n.pan }
    place lanes n =
      let
        sameChord = A.findIndex (\l -> l.lastTick == n.tick && l.lastLen == n.len && l.chordSize < 8) lanes
        idx = case sameChord of
          Just i -> Just i
          Nothing ->
            let
              free = A.filter (\x -> x.l.end <= n.tick) (A.mapWithIndex (\i l -> { i, l }) lanes)
              sorted = sortWithImpl (\a b -> toN (absI (a.l.lastNote - n.note) - absI (b.l.lastNote - n.note))) free
            in
              _.i <$> A.head sorted
        upd l = l
          { chordSize = if l.lastTick == n.tick then l.chordSize + 1 else 1
          , notes = A.snoc l.notes n
          , lastTick = n.tick
          , lastLen = n.len
          , lastNote = n.note
          , end = n.tick + n.len
          }
      in
        case idx of
          Just i -> fromMaybe lanes (A.modifyAt i upd lanes)
          Nothing -> A.snoc lanes (upd { notes: [], end: 0.0, lastTick: -1.0, lastLen: 0.0, chordSize: 0, lastNote: n.note })
  in
    map _.notes (foldl place [] q)
  where
  absI x = if x < 0 then -x else x

-- ================================================================== 書き出し
vlqBytes :: Number -> Array Int
vlqBytes v0 =
  let
    v = max 0 (truncI (N.round v0))
    go x acc = if x == 0 then acc else go (shr x 7) (A.cons ((x .&. 0x7f) .|. 0x80) acc)
  in
    go (shr v 7) [ v .&. 0x7f ]

type TEv = { tick :: Number, order :: Number, bytes :: Array Int }

-- | トラック 1 つ分のイベントを時刻順に並べて、SMF のトラックのバイト列にする (デルタタイム + イベント)
trackBytes :: Array TEv -> Array Int
trackBytes events =
  let
    sorted = sortWithImpl (\a b -> if a.tick /= b.tick then a.tick - b.tick else a.order - b.order) events
    r = foldl (\acc e -> { out: acc.out <> vlqBytes (e.tick - acc.last) <> e.bytes, last: e.tick }) { out: [], last: 0.0 } sorted
  in
    r.out <> vlqBytes 0.0 <> [ 0xff, 0x2f, 0x00 ]

-- | メタイベント (FF タイプ 長さ データ) のバイト列
metaBytes :: Int -> Array Int -> Array Int
metaBytes typ dat = [ 0xff, typ ] <> vlqBytes (toN (A.length dat)) <> dat

-- | MML のテキストから SMF (MIDI ファイル) のバイト列を作る (MIDI の書き出し)。
-- | gmOf は音色番号 → GM のプログラム番号。コンパイルしたイベントを MIDI のノートオン・オフにする
fromMML :: String -> (Int -> Int) -> { bytes :: Array Int, errors :: Array String }
fromMML text gmOf =
  let
    res = Mml.compile text
    meter = case Re.match (Re.unsafeRegex "^\\s*#meter\\s+(\\d+)\\s*\\/\\s*(\\d+)" Re.multiline) text of
      Just m
        | Just n <- join (NEA.index m 1) >>= Int.fromString
        , Just dd <- join (NEA.index m 2) >>= Int.fromString
        , A.elem dd [ 1, 2, 4, 8, 16 ] -> { num: clampI 1 32 n, den: dd }
      _ -> { num: 4, den: 4 }
    key = case Re.match (Re.unsafeRegex "^\\s*#key\\s+([+-]?\\d+)" Re.multiline) text of
      Just m | Just k <- join (NEA.index m 1) >>= \s -> Int.fromString (if S.take 1 s == "+" then S.drop 1 s else s) -> clampI (-7) 7 k
      _ -> 0
    -- 0 番トラック: テンポ・拍子・調
    cond =
      [ { tick: 0.0, order: 0.0, bytes: metaBytes 0x58 [ meter.num, truncI (N.round (N.log (toN meter.den) / N.ln2)), 24, 8 ] }
      , { tick: 0.0, order: 0.0, bytes: metaBytes 0x59 [ key .&. 0xff, 0 ] }
      ] <> map (\t -> let us = truncI (N.round (60.0e6 / t.bpm)) in { tick: N.round t.tick, order: 0.0, bytes: metaBytes 0x51 [ shr us 16 .&. 0xff, shr us 8 .&. 0xff, us .&. 0xff ] }) res.tempos
    -- チャンネルの割り当て: 15 トラック以下ならトラックごと、それ以上は同じ音色をまとめる
    melodic = A.filter (not <<< _.rhythm) res.tracks
    chans = [ 0, 1, 2, 3, 4, 5, 6, 7, 8, 10, 11, 12, 13, 14, 15 ]
    chOfName =
      if A.length melodic <= A.length chans then Map.fromFoldable (A.mapWithIndex (\i t -> Tuple t.name (fromMaybe 0 (A.index chans i))) melodic)
      else
        let
          step acc t =
            let p = fromMaybe 0 (_.patch <$> A.head t.notes)
            in case Map.lookup p acc.byPatch of
              Just c -> acc { m = Map.insert t.name c acc.m }
              Nothing ->
                let c = fromMaybe 0 (A.index chans (Map.size acc.byPatch `mod` A.length chans))
                in { byPatch: Map.insert p c acc.byPatch, m: Map.insert t.name c acc.m }
        in
          (foldl step { byPatch: Map.empty, m: Map.empty } melodic).m
    velOf vol = clampI 1 127 (truncI (N.round (127.0 * N.pow 10.0 (toN (vol - 15) / 20.0))))
    trackEvs t =
      let
        nameEv = { tick: 0.0, order: 0.0, bytes: metaBytes 0x03 (utf8Bytes (if t.rhythm then "R (Drums)" else t.name)) }
      in
        if t.rhythm then
          A.cons nameEv $ A.concatMap (\n ->
            let
              note = drumToGM (fromMaybe 'S' (SCU.charAt n.drum Mml.drums))
              on = N.round n.tick
            in
              [ { tick: on, order: 2.0, bytes: [ 0x99, note, velOf n.vol ] }
              , { tick: on + toN (max 1 (min (truncI (N.round n.gate)) 12)), order: 1.0, bytes: [ 0x89, note, 0 ] }
              ]) t.notes
        else
          let
            ch = fromMaybe 0 (Map.lookup t.name chOfName)
            step acc n =
              let
                on = N.round n.tick
                g = gmOf n.patch
                e1 = if g /= acc.prog then [ { tick: on, order: 1.5, bytes: [ 0xc0 .|. ch, g .&. 0x7f ] } ] else []
                e2 = if n.pan /= acc.pan then [ { tick: on, order: 1.5, bytes: [ 0xb0 .|. ch, 10, n.pan .&. 0x7f ] } ] else []
                e3 =
                  [ { tick: on, order: 2.0, bytes: [ 0x90 .|. ch, n.note, velOf n.vol ] }
                  , { tick: max (on + 1.0) (N.round (n.tick + n.gate)), order: 1.0, bytes: [ 0x80 .|. ch, n.note, 0 ] }
                  ]
              in
                { evs: acc.evs <> e1 <> e2 <> e3, prog: g, pan: n.pan }
            r = foldl step { evs: [ nameEv ], prog: -1, pan: -1 } t.notes
            progEv = if r.prog < 0 then [ { tick: 0.0, order: 1.5, bytes: [ 0xc0 .|. ch, 0 ] } ] else []
          in
            r.evs <> progEv <> [ { tick: 0.0, order: 1.4, bytes: [ 0xb0 .|. ch, 7, 100 ] } ]
    chunks = A.cons (trackBytes cond) (map (trackBytes <<< trackEvs) res.tracks)
    str s = map (\c -> fromMaybe 0 (A.index (utf8Bytes s) c)) (A.range 0 (S.length s - 1))
    u32 v = [ zshr v 24 .&. 0xff, zshr v 16 .&. 0xff, zshr v 8 .&. 0xff, v .&. 0xff ]
    u16 v = [ shr v 8 .&. 0xff, v .&. 0xff ]
    header = str "MThd" <> u32 6 <> u16 1 <> u16 (A.length chunks) <> u16 Mml.tpq
    body = A.concatMap (\c -> str "MTrk" <> u32 (A.length c) <> c) chunks
  in
    { bytes: header <> body, errors: res.errors }

