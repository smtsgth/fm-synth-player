-- | スタンダード MIDI ファイル (SMF) の読み込み・書き出し
-- |
-- | parse bytes          → { format, division, tracks }
-- | toScore bytes opts   → { score, warnings }   楽譜モデル (Score.Model) に変換
-- | fromMML text gmOf    → { bytes, errors }     (SMF フォーマット 1、分解能 48)
-- |
-- | 中の流れ
-- |   読み込み  parse (バイト列 → イベント) → readEvents (時刻順に音を組み立てる) → buildScore (楽譜にする)
-- |   書き出し  fromMML (MML を演奏イベントにして、トラックごとのバイト列にする)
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

import Control.Monad.ST (ST, run, while)
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as Ref
import Data.Array as A
import Data.Array.ST as STA
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldl, minimum)
import Data.Int.Bits ((.&.), (.|.), shl, shr, zshr)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as N
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Mml as Mml
import Presets (centerPan, maxNote)
import Score.Model as SM
import Util (clampI, fromCharCodes, sortWithImpl, toN, truncI, utf8Bytes)
import UiText as Txt


-- | MML と同じ 1 四分音符あたりのティック数 (Number 版)
tpq :: Number
tpq = toN Mml.tpq

-- ------------------------------------------------------------------ SMF の形式の値
-- | ステータスバイト (上位 4 ビットが種類、下位 4 ビットがチャンネル)
statusNoteOff :: Int
statusNoteOff = 0x80

statusNoteOn :: Int
statusNoteOn = 0x90

statusControl :: Int
statusControl = 0xb0

statusProgram :: Int
statusProgram = 0xc0

statusChannelPressure :: Int
statusChannelPressure = 0xd0

statusSysex :: Int
statusSysex = 0xf0

statusSysexContinue :: Int
statusSysexContinue = 0xf7

statusMeta :: Int
statusMeta = 0xff

-- | 使うメタイベントの種類
metaTrackName :: Int
metaTrackName = 0x03

metaEndOfTrack :: Int
metaEndOfTrack = 0x2f

metaTempo :: Int
metaTempo = 0x51

metaTimeSig :: Int
metaTimeSig = 0x58

metaKeySig :: Int
metaKeySig = 0x59

-- | 使うコントロール番号
ccModulation :: Int
ccModulation = 1

ccVolume :: Int
ccVolume = 7

ccPan :: Int
ccPan = 10

ccExpression :: Int
ccExpression = 11

-- | コントローラの値を元に戻す指定 (モジュレーションは 0 に戻る)
ccResetControllers :: Int
ccResetControllers = 121

-- | チャンネル数と、ドラムのチャンネル (10。番号は 0 始まり)
midiChannels :: Int
midiChannels = 16

drumChannel :: Int
drumChannel = 9

-- | 指定がないときのチャンネル音量 (CC7)・エクスプレッション (CC11)。書き出すときも、この音量を入れる
defaultChannelVolume :: Int
defaultChannelVolume = 100

defaultExpression :: Int
defaultExpression = 127

-- | ヘッダの分解能が 0 のときに使う、4 分音符あたりのティック数
defaultDivision :: Int
defaultDivision = 480

-- | テンポは 4 分音符のマイクロ秒で表すので、BPM との変換に使う
usPerMinute :: Number
usPerMinute = 60.0e6

-- | 拍子のメタイベントの残りの値: メトロノーム 1 打の MIDI クロック数と、4 分音符に入る 32 分音符の数
clocksPerClick :: Int
clocksPerClick = 24

thirtySecondsPerQuarter :: Int
thirtySecondsPerQuarter = 8

-- ------------------------------------------------------------------ 読み込み時の調整値
-- | 時刻を寄せる格子: 32 分音符と 16 分 3 連符
gridStraight :: Number
gridStraight = tpq / 8.0

gridTriplet :: Number
gridTriplet = tpq / 6.0

-- | 3 連符の格子に寄せるのは、こちらの方がこれより大きく近いとき (ティック)
gridPreference :: Number
gridPreference = 0.01

-- | 次の音の始まりまでの隙間が、この長さ (16 分音符) か間隔のこの割合以下なら、そこまで伸ばす
legatoGap :: Number
legatoGap = tpq / 4.0

legatoGapRatio :: Number
legatoGapRatio = 0.25

-- | 音価に寄せるのは、実際の長さがその音価のこの割合の範囲にあるとき
minLenRatio :: Number
minLenRatio = 0.6

maxLenRatio :: Number
maxLenRatio = 1.05

-- | 1 つの和音にまとめる音の数の上限
maxMidiChord :: Int
maxMidiChord = 8

-- | 音量がパートの音量と 1 段 (volumeJitter) 以内の音がこの割合以上あれば、強弱をなくしてそろえる
volumeJitter :: Int
volumeJitter = 1

uniformVolumeRatio :: Number
uniformVolumeRatio = 0.9

-- | 音量の変換: MIDI の値は音の大きさに 2 乗で効くとみなす (dB = 40 log10(値 / 127))。0 はこの dB にする
velocityDbPerDecade :: Number
velocityDbPerDecade = 40.0

-- | 書き出すドラムのノートオフは、遅くともこの長さ (16 分音符) の後にする
maxDrumTicks :: Int
maxDrumTicks = Mml.tpq / 4

silentDb :: Number
silentDb = -96.0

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

-- | ファイルを読み進める位置と、最初に起きたエラー。
-- | エラーが起きても例外にはせず err に記録して読み続け (末尾より先は 0 として読む)、
-- | 区切りのところで err を見て打ち切る
type Bytes r =
  { d :: Array Int -- ファイル全体 (1 バイトずつ)
  , pos :: STRef r Int -- 読み位置
  , err :: STRef r (Maybe String) -- 最初のエラー (無ければ Nothing)
  }

-- | SMF のバイト列を、ヘッダの値と、トラックごとのイベント列にする。
-- | RIFF でくるまれた RMID も読む。時間の単位が SMPTE 形式のファイルには対応しない
parse :: Array Int -> Either String MidiFile
parse d = run do
  pos <- Ref.new 0
  err <- Ref.new Nothing
  let bs = { d, pos, err }
  skipRmid bs
  okHead <- (_ == Nothing) <$> Ref.read err
  th <- tag bs
  if not okHead || th /= "MThd" then pure (Left Txt.midi.notMidi)
  else do
    hlen <- u32 bs -- ヘッダの長さ (普通は 6)
    hstart <- Ref.read pos
    format <- u16 bs
    ntrks <- u16 bs
    division <- u16 bs
    -- ヘッダが 6 バイトより長いときは、残りを飛ばす
    _ <- Ref.write (chunkEnd (A.length d) hstart hlen) pos
    -- 分解能の最上位ビットが 1 なら SMPTE 形式
    if division .&. 0x8000 /= 0 then pure (Left Txt.midi.smpte)
    else do
      tracks <- readTracks bs ntrks
      e <- Ref.read err
      pure case e of
        Just msg -> Left msg
        Nothing -> Right { format, division, tracks }

-- | i 番目のバイト (範囲外は 0)
byteAt :: Array Int -> Int -> Int
byteAt d i = fromMaybe 0 (A.index d i)

-- | エラーを記録する (残すのは最初の 1 つ)
failWith :: forall r. Bytes r -> String -> ST r Unit
failWith bs msg = do
  e <- Ref.read bs.err
  when (e == Nothing) $ void $ Ref.write (Just msg) bs.err

-- | n バイト残っていなければエラーにする
need :: forall r. Bytes r -> Int -> ST r Unit
need bs n = do
  p <- Ref.read bs.pos
  when (p + n > A.length bs.d) $ failWith bs Txt.midi.truncated

-- | n バイト進めて、進む前の位置を返す
consume :: forall r. Bytes r -> Int -> ST r Int
consume bs n = do
  need bs n
  p <- Ref.read bs.pos
  _ <- Ref.write (p + n) bs.pos
  pure p

-- | u8・u16・u32: 符号なしの整数を 1・2・4 バイト読む (上の桁が先 = ビッグエンディアン)。
-- | u32 の zshr 0 は、2^31 以上の値を負にしないため
u8 :: forall r. Bytes r -> ST r Int
u8 bs = byteAt bs.d <$> consume bs 1

u16 :: forall r. Bytes r -> ST r Int
u16 bs = consume bs 2 <#> \p -> shl (byteAt bs.d p) 8 .|. byteAt bs.d (p + 1)

u32 :: forall r. Bytes r -> ST r Int
u32 bs = consume bs 4 <#> \p -> (shl (byteAt bs.d p) 24 .|. shl (byteAt bs.d (p + 1)) 16 .|. shl (byteAt bs.d (p + 2)) 8 .|. byteAt bs.d (p + 3)) `zshr` 0

-- | チャンクの終わりの位置。長さがファイルより大きい (壊れている) ときは末尾にする。
-- | そのまま足すと 32 ビットを超えて負の位置になり、読み込みが終わらなくなる
chunkEnd :: Int -> Int -> Int -> Int
chunkEnd fileLen start l = if l < 0 || l > fileLen - start then fileLen else start + l

-- | i 番目からの 4 バイトを文字列にする
tagAt :: Array Int -> Int -> String
tagAt d p = fromCharCodes (map (byteAt d) [ p, p + 1, p + 2, p + 3 ])

-- | 4 文字の識別子 ("MThd" など) を読む
tag :: forall r. Bytes r -> ST r String
tag bs = tagAt bs.d <$> consume bs 4

-- | 可変長の数 (最大 4 バイト)。各バイトの下位 7 ビットが値で、最上位ビットが 1 なら次のバイトに続く
vlq :: forall r. Bytes r -> ST r Int
vlq bs = do
  vR <- Ref.new 0
  iR <- Ref.new 0
  doneR <- Ref.new false
  while ((\i dn -> i < 4 && not dn) <$> Ref.read iR <*> Ref.read doneR) do
    b <- u8 bs
    _ <- Ref.modify (\v -> shl v 7 .|. (b .&. 0x7f)) vR
    _ <- Ref.modify (_ + 1) iR
    when (b .&. 0x80 == 0) $ void $ Ref.write true doneR
  Ref.read vR

-- | RIFF でくるまれた RMID にも対応する: RIFF なら data チャンクの中身の先頭へ、そうでなければ先頭へ。
-- | RIFF の長さは SMF と逆の下の桁が先 (リトルエンディアン) で、奇数の長さのチャンクは 1 バイト詰め物がある
skipRmid :: forall r. Bytes r -> ST r Unit
skipRmid bs = do
  t0 <- tag bs
  if t0 == "RIFF" then do
    _ <- Ref.write 12 bs.pos
    goR <- Ref.new true
    while ((\p g -> g && p + 8 <= A.length bs.d) <$> Ref.read bs.pos <*> Ref.read goR) do
      p <- Ref.read bs.pos
      let
        id = tagAt bs.d p
        l = byteAt bs.d (p + 4) .|. shl (byteAt bs.d (p + 5)) 8 .|. shl (byteAt bs.d (p + 6)) 16 .|. shl (byteAt bs.d (p + 7)) 24
      _ <- Ref.write (p + 8) bs.pos
      if id == "data" then void $ Ref.write false goR
      else void $ Ref.write (chunkEnd (A.length bs.d) (p + 8) (l + (l .&. 1))) bs.pos
  else void $ Ref.write 0 bs.pos

-- | ヘッダの後のトラックを順に読む (MTrk でないチャンクは飛ばす)。
-- | 読むのはヘッダに書かれた本数まで。長さが壊れたチャンクは、ファイルの末尾までとみなす
readTracks :: forall r. Bytes r -> Int -> ST r (Array (Array MidiEvent))
readTracks bs ntrks = do
  tracks <- STA.new
  tR <- Ref.new 0
  let len = A.length bs.d
  while ((\t p e -> t < ntrks && p + 8 <= len && e == Nothing) <$> Ref.read tR <*> Ref.read bs.pos <*> Ref.read bs.err) do
    id <- tag bs
    l <- u32 bs
    p0 <- Ref.read bs.pos
    let end = chunkEnd len p0 l
    if id /= "MTrk" then void $ Ref.write end bs.pos
    else do
      evs <- readTrack bs end
      _ <- STA.push evs tracks
      void $ Ref.modify (_ + 1) tR
  STA.freeze tracks

-- | トラック 1 本 (end まで) のイベントを読む。
-- |   - 各イベントの前の可変長の数は、直前からの時間差。足していって、トラックの先頭からの時刻にする
-- |   - ステータスバイトを省略した「ランニングステータス」にも対応する
-- |   - メタイベントは残し、システムエクスクルーシブは飛ばす。ベロシティ 0 のノートオンはノートオフとして扱う
-- |   - 使うのはノートオン・オフ、コントロールチェンジ、プログラムチェンジだけ
-- | トラックの終わり (FF 2F) の後ろに余分なバイトがあっても、読み位置は end にそろえる
readTrack :: forall r. Bytes r -> Int -> ST r (Array MidiEvent)
readTrack bs end = do
  evs <- STA.new
  tickR <- Ref.new 0
  runningR <- Ref.new 0
  stopR <- Ref.new false
  while ((\p s e -> p < end && not s && e == Nothing) <$> Ref.read bs.pos <*> Ref.read stopR <*> Ref.read bs.err) do
    dt <- vlq bs
    tick <- Ref.modify (_ + dt) tickR
    p <- Ref.read bs.pos
    let st0 = byteAt bs.d p
    st <-
      if st0 .&. 0x80 /= 0 then do
        _ <- Ref.write (p + 1) bs.pos
        when (st0 < statusSysex) $ void $ Ref.write st0 runningR
        pure st0
      else Ref.read runningR
    if st == statusMeta then do
      typ <- u8 bs
      l2 <- vlq bs
      need bs l2
      q <- Ref.read bs.pos
      _ <- Ref.write (q + l2) bs.pos
      _ <- STA.push { tick, kind: "meta", ch: 0, a: 0, b: 0, meta: typ, dat: A.slice q (q + l2) bs.d } evs
      when (typ == metaEndOfTrack) $ void $ Ref.write true stopR
    else if st == statusSysex || st == statusSysexContinue then do -- システムエクスクルーシブは読み飛ばす
      l2 <- vlq bs
      void $ Ref.modify (_ + l2) bs.pos
    else do
      let
        hi = st .&. 0xf0
        ch = st .&. 0x0f
      if hi == 0 then failWith bs Txt.midi.broken
      else do
        a <- u8 bs
        b <- if hi == statusProgram || hi == statusChannelPressure then pure 0 else u8 bs
        let ev kind = { tick, kind, ch, a, b, meta: 0, dat: [] }
        if hi == statusNoteOn && b > 0 then void $ STA.push (ev "on") evs
        else if hi == statusNoteOff || hi == statusNoteOn then void $ STA.push (ev "off") evs
        else if hi == statusControl then void $ STA.push (ev "cc") evs
        else if hi == statusProgram then void $ STA.push (ev "program") evs
        else pure unit
  _ <- Ref.write end bs.pos
  STA.freeze evs

-- | 時刻を 4 分音符 = 48 に直して、32 分 (gridStraight) か 16 分 3 連 (gridTriplet) の格子の近い方に寄せる
snap :: Number -> Number
snap t =
  let
    a = N.round (t / gridStraight) * gridStraight
    b = N.round (t / gridTriplet) * gridTriplet
  in
    if N.abs (b - t) < N.abs (a - t) - gridPreference then b else a

-- | 音の長さをきれいな音価に丸めるときの候補 (ティック。全音符 192〜64 分音符、付点、3 連符など)
niceLens :: Array Number
niceLens = [ 192.0, 96.0, 48.0, 24.0, 12.0, 6.0, 144.0, 72.0, 36.0, 18.0, 9.0, 64.0, 32.0, 16.0, 8.0, 288.0, 384.0 ]

-- | MIDI の値 (ベロシティ・CC7・CC11, 0〜127) → dB。127 を 0 dB とする二乗則に近い曲線で、0 は silentDb
dbOf :: Number -> Number
dbOf x = if x <= 0.0 then silentDb else velocityDbPerDecade * (N.log (x / toN maxNote) / N.ln10)

-- | ベロシティ・チャンネル音量 (CC7)・エクスプレッション (CC11) を足し合わせて MML の音量 (1〜maxVol) にする。
-- | MML の音量は 1 段が volStepDb なので、dB の和をそれで割る
volOf :: Int -> Int -> Int -> Int
volOf vel cc7 cc11 = clampI 1 Mml.maxVol (truncI (N.round (toN Mml.maxVol + (dbOf (toN vel) + dbOf (toN cc7) + dbOf (toN cc11)) / Mml.volStepDb)))

-- | パート名を n 個作る (A, B, … Z, 続いて A1 …)
partNames :: Int -> Array String
partNames n = A.take n do
  k <- A.range 0 9 -- 2 周目からは番号を付ける (A2 …)
  c <- A.range (toCharCode 'A') (toCharCode 'Z')
  let l = fromCharCodes [ c ]
  if l == "R" then [] else [ if k > 0 then l <> show (k + 1) else l ]

-- | 配列の最頻値 (空なら def)。曲全体の拍子・テンポなどの代表値を選ぶのに使う
mostCommon :: Array Int -> Int -> Int
mostCommon arr def = (foldl step { m: Map.empty, best: def, bc: 0 } arr).best
  where
  step st v =
    let c = fromMaybe 0 (Map.lookup v st.m) + 1
    in if c > st.bc then { m: Map.insert v c st.m, best: v, bc: c } else st { m = Map.insert v c st.m }

-- | MIDI から読み取った音 1 つ。時刻はティック (4 分音符 = 48)、vol は MML の音量 (1〜15)、
-- | track はトラックの番号、k は鳴り始めの順の番号
type RawNote = { start :: Number, end :: Number, ch :: Int, note :: Int, vel :: Int, program :: Int, vol :: Int, pan :: Int, modDepth :: Int, track :: Int, k :: Int }

-- | 開始と長さを整えた後の音 (パートの音符のもと)
type QNote = { tick :: Number, len :: Number, note :: Int, vol :: Int, patch :: Int, pan :: Int, modDepth :: Int }

-- | リズムの打点
type Hit = { tick :: Number, len :: Number, drum :: Int, vol :: Int }

-- | MIDI から読み取った、テンポ・拍子・調の指定と音の列
type Events =
  { tempos :: Array Mml.Tempo
  , meters :: Array { tick :: Number, n :: Int, d :: Int }
  , keys :: Array { tick :: Number, sf :: Int }
  , notes :: Array RawNote -- 鳴り始めの順
  }

-- | SMF (標準 MIDI ファイル) のバイト列を楽譜モデルに変換する。
-- | トラック・チャンネルを MML のパートに振り分け、休符やタイを入れて、長さを niceLens に丸める。
-- | 失敗したら Left (理由)、成功したら楽譜と警告 (パート数の超過など) を返す。
-- | opts.maxParts はメロディのパートの上限、opts.keepLeadingRest は先頭の音のない小節を残すか
toScore :: Array Int -> { maxParts :: Int, keepLeadingRest :: Boolean } -> Either String { score :: SM.Score, warnings :: Array String }
toScore buf opts = parse buf >>= (readEvents >>> buildScore opts)

-- | 全トラックのイベントを時刻順に処理して、テンポ・拍子・調の指定と、音 (始まりと終わり) を集める。
-- | コントロールチェンジが他のトラックにあることもあるので、トラックをまたいで時刻順に読む
-- | (同じ時刻なら、トラックの順、トラックの中の順)。
-- |   - 時刻はファイルの分解能から、4 分音符 = 48 ティックに直す
-- |   - チャンネルごとの音色・音量 (CC7)・エクスプレッション (CC11)・パン (CC10)・モジュレーション (CC1) を覚えておき、
-- |     音の始まりの時点の値を使う
-- |   - ノートオフは、同じチャンネル・同じ高さで鳴っている一番古い音を終わらせる
-- |   - 終わりのない音は 4 分音符にする
-- | 音は番号をキーにした Map で持つ (配列は途中を 1 つ書き換えるたびに全体の写しができるので、
-- | 大きなファイルではとても遅くなる)
readEvents :: MidiFile -> Events
readEvents mf =
  let
    -- ファイルの 1 ティックが、MML の何ティックか (分解能が 0 なら 480 とみなす)
    scale = tpq / toN (if mf.division == 0 then defaultDivision else mf.division)
    all = sortWithImpl (\x y -> if x.e.tick /= y.e.tick then toN (x.e.tick - y.e.tick) else if x.track /= y.track then toN (x.track - y.track) else toN (x.k - y.k))
      (A.concat (A.mapWithIndex (\ti evs -> A.mapWithIndex (\k e -> { e, track: ti, k }) evs) mf.tracks))
    initCh = { program: 0, cc7: defaultChannelVolume, cc11: defaultExpression, pan: centerPan, modDepth: 0 }
    -- notes は音の番号 (鳴り始めの順) → 音。open はチャンネルと高さ → 鳴っている音の番号 (古い順)
    init = { tempos: [], meters: [], keys: [], notes: Map.empty, count: 0, open: Map.empty, chs: A.replicate midiChannels initCh }
    step acc { e, track } =
      let
        t = toN e.tick * scale
        cs = fromMaybe initCh (A.index acc.chs e.ch)
        setCs c = acc { chs = fromMaybe acc.chs (A.updateAt e.ch c acc.chs) }
        nkey = e.ch * (maxNote + 1) + e.a -- チャンネルと高さの組
      in
        case e.kind of
          -- テンポ (4 分音符のマイクロ秒)、拍子 (分母は 2 の何乗か)、調 (♯ の数、符号つき 1 バイト)
          "meta"
            | e.meta == metaTempo && A.length e.dat >= 3 ->
                let us = shl (byteAt e.dat 0) 16 .|. shl (byteAt e.dat 1) 8 .|. byteAt e.dat 2
                in if us > 0 then acc { tempos = A.snoc acc.tempos { tick: snap t, bpm: Mml.clampBpm (N.round ((usPerMinute / toN us) * 100.0) / 100.0) } } else acc
            | e.meta == metaTimeSig && A.length e.dat >= 2 -> acc { meters = A.snoc acc.meters { tick: t, n: byteAt e.dat 0, d: truncI (N.pow 2.0 (toN (byteAt e.dat 1))) } }
            | e.meta == metaKeySig && A.length e.dat >= 1 -> acc { keys = A.snoc acc.keys { tick: t, sf: shr (shl (byteAt e.dat 0) 24) 24 } }
            | otherwise -> acc
          "program" -> setCs cs { program = e.a }
          "cc"
            | e.a == ccVolume -> setCs cs { cc7 = e.b }
            | e.a == ccExpression -> setCs cs { cc11 = e.b }
            | e.a == ccPan -> setCs cs { pan = e.b }
            | e.a == ccModulation -> setCs cs { modDepth = e.b }
            | e.a == ccResetControllers -> setCs cs { modDepth = 0 }
            | otherwise -> acc
          "on" ->
            let
              idx = acc.count
              n = { start: t, end: -1.0, ch: e.ch, note: e.a, vel: e.b, program: cs.program, vol: volOf e.b cs.cc7 cs.cc11, pan: cs.pan, modDepth: cs.modDepth, track, k: idx }
            in
              acc { notes = Map.insert idx n acc.notes, count = idx + 1, open = Map.insert nkey (A.snoc (fromMaybe [] (Map.lookup nkey acc.open)) idx) acc.open }
          "off" ->
            case Map.lookup nkey acc.open >>= A.uncons of
              Just { head: idx, tail } -> acc { notes = Map.update (Just <<< (_ { end = t })) idx acc.notes, open = Map.insert nkey tail acc.open }
              Nothing -> acc
          _ -> acc
    r = foldl step init all
    -- 終わり (ノートオフ) のない音は 4 分音符にする
    close n = if n.end < 0.0 then n { end = n.start + tpq } else n
  in
    { tempos: r.tempos, meters: r.meters, keys: r.keys, notes: map close (A.fromFoldable (Map.values r.notes)) }

-- | 読み取った指定と音から楽譜を組み立てる。
-- |   1. 拍子・調は曲の先頭の指定を使う (途中の拍子の変更は、警告して無視する)
-- |   2. 音をトラック × チャンネルごとに分け、重なる音を別のレーンにする (splitVoices)
-- |   3. レーンがパートの上限より多ければ、音の少ないものから省く (limitLanes)
-- |   4. レーンごとにパートを作る (mkPart。ドラムはまとめて mkRhythmPart)
-- |   5. 先頭の音のない小節を詰め、テンポの位置もそれに合わせる (shiftTempos)
-- | 楽譜の終わりは、最後の音を含む小節の終わり
buildScore :: { maxParts :: Int, keepLeadingRest :: Boolean } -> Events -> Either String { score :: SM.Score, warnings :: Array String }
buildScore opts ev =
  let
    -- 拍子・調は、曲の先頭 (最初の 4 分音符の間) の指定を使う
    meter = case A.find (\m -> m.tick < tpq) ev.meters of
      Just m | A.elem m.d SM.meterDens && m.n >= 1 && m.n <= SM.maxMeterNum -> { num: m.n, den: m.d }
      _ -> SM.defaultMeter
    w1 = if A.any (\m -> m.tick >= tpq && (m.n /= meter.num || m.d /= meter.den)) ev.meters then [ Txt.midi.meterChangeIgnored ] else []
    key = (\k -> clampI (-SM.maxKeyAccs) SM.maxKeyAccs k.sf) <$> A.find (\k -> k.tick < tpq) ev.keys
    voices = splitVoices ev.notes
    kept = limitLanes opts.maxParts voices.lanes
    names = partNames (A.length kept.lanes)
    melParts = A.mapWithIndex (\i ns -> mkPart (fromMaybe "A" (A.index names i)) ns) kept.lanes
    parts = melParts <> A.fromFoldable (mkRhythmPart <$> voices.rhythm)
    w2 = (if kept.dropped > 0 then [ Txt.midi.partsDropped { max: show opts.maxParts, count: show kept.dropped } ] else [])
      <> (if voices.droppedDrums > 0 then [ Txt.midi.drumsDropped { count: show voices.droppedDrums } ] else [])
    bar = SM.barTicksOf meter
    -- 先頭の音のない小節 (音色設定などのための準備の小節) を詰める
    firstTick = minimum (A.mapMaybe (\p -> _.tick <$> A.head p.notes) parts)
    shift = case firstTick of
      Just ft | not opts.keepLeadingRest -> N.floor (ft / bar) * bar
      _ -> 0.0
    parts' = if shift > 0.0 then map (\p -> p { notes = map (\n -> n { tick = n.tick - shift }) p.notes }) parts else parts
    w3 = if shift > 0.0 then [ Txt.midi.leadingBarsTrimmed { count: show (truncI (shift / bar)) } ] else []
    lastTick = foldl (\m n -> max m n.end) 0.0 ev.notes
    endTick = max bar (N.ceil ((snap lastTick - shift) / bar) * bar)
    tempos = shiftTempos shift endTick ev.tempos
  in
    if A.null parts then Left Txt.midi.noNotes
    else Right
      { score: SM.renumber { meter, key, tempos, endTick, parts: parts' }
      , warnings: w1 <> w2 <> w3
      }

-- | 音をトラック × チャンネルごとに分け (最初の音の時刻順)、チャンネル 10 はドラムの打点に、ほかはレーンにする。
-- | レーンはパート 1 つ分の音の列。ドラムは全部まとめて 1 つ (rhythm) にする。
-- | 対応する文字のない打楽器は数えて省く。打点の長さは 4 分音符まで
splitVoices :: Array RawNote -> { rhythm :: Maybe (Array Hit), droppedDrums :: Int, lanes :: Array (Array QNote) }
splitVoices notes = foldl add { rhythm: Nothing, droppedDrums: 0, lanes: [] } order
  where
  groupKeys = A.nub (map (\n -> Tuple n.track n.ch) notes)
  groups = map (\gk -> A.filter (\n -> Tuple n.track n.ch == gk) notes) groupKeys
  order = sortWithImpl (\x y -> start0 x - start0 y) groups
  start0 g = fromMaybe 0.0 (_.start <$> A.head g)
  add acc list0 =
    let
      list = sortWithImpl (\x y -> if x.start /= y.start then x.start - y.start else toN (x.note - y.note)) list0
      ch = fromMaybe 0 (_.ch <$> A.head list)
    in
      if ch == drumChannel then
        let hits = A.mapMaybe drumHit list
        in acc { rhythm = Just (fromMaybe [] acc.rhythm <> hits), droppedDrums = acc.droppedDrums + A.length list - A.length hits }
      else acc { lanes = acc.lanes <> melodicLanes list }
  drumHit n = gmToDrum n.note <#> \k ->
    let
      s = snap n.start
      e = max (s + gridStraight) (snap n.end)
    in
      { tick: s, len: min (e - s) tpq, drum: Mml.drumIndex k, vol: n.vol }

-- | パートが多すぎるときは、音の少ないレーンから落とす (残すレーンは元の順)。dropped は落とした音の数
limitLanes :: Int -> Array (Array QNote) -> { lanes :: Array (Array QNote), dropped :: Int }
limitLanes maxParts lanes =
  if A.length lanes <= maxParts then { lanes, dropped: 0 }
  else
    let
      sorted = sortWithImpl (\x y -> toN (A.length y.ns - A.length x.ns)) (A.mapWithIndex (\i ns -> { ns, i }) lanes)
      keep = sortWithImpl (\x y -> toN (x.i - y.i)) (A.take maxParts sorted)
    in
      { lanes: map _.ns keep, dropped: foldl (\m x -> m + A.length x.ns) 0 (A.drop maxParts sorted) }

-- | テンポを、詰めた分 (shift) だけ前へずらす。詰めた位置で効いているテンポを先頭 (0) に置き、
-- | 曲の終わり (endTick) 以降のものは捨てる。同じ時刻のテンポは後のものを使う
shiftTempos :: Number -> Number -> Array Mml.Tempo -> Array Mml.Tempo
shiftTempos shift endTick tempos =
  let
    tp = sortWithImpl (\x y -> x.tick - y.tick) tempos
    startBpm = foldl (\b t -> if t.tick <= shift then t.bpm else b) Mml.defaultBpm tp
    tmap = foldl (\m t -> if t.tick > shift && t.tick - shift < endTick then Map.insert (t.tick - shift) t.bpm m else m) (Map.singleton 0.0 startBpm) tp
  in
    map (\(Tuple tick bpm) -> { tick, bpm }) (Map.toUnfoldable tmap)

-- | 整数の絶対値
absI :: Int -> Int
absI x = if x < 0 then -x else x

-- | レーン 1 本 → メロディのパート。いちばん多い音量・音色・定位・ビブラートをパートの設定にして、違う音だけ個別に持つ
mkPart :: String -> Array QNote -> SM.Part
mkPart name ns =
  let
    vol = mostCommon (map _.vol ns) Mml.defaultVol
    patch = mostCommon (map _.patch ns) 0
    pan = mostCommon (map _.pan ns) centerPan
    modDepth = mostCommon (map _.modDepth ns) 0
    -- 強弱の細かい揺れは消す (ほとんどの音がパートの音量の ±volumeJitter なら全部そろえる)
    near = toN (A.length (A.filter (\n -> absI (n.vol - vol) <= volumeJitter) ns)) / toN (A.length ns)
    p0 = SM.newPart name false patch
  in
    p0
      { vol = vol
      , pan = pan
      , modDepth = modDepth
      , notes = ns <#> \n ->
          (SM.mkNote n.tick n.len (clampI SM.noteMin SM.noteMax n.note) (-1))
            { vol = if near < uniformVolumeRatio && n.vol /= vol then n.vol else -1
            , patch = if n.patch /= patch then n.patch else -1
            , pan = if n.pan /= pan then n.pan else -1
            , modDepth = if n.modDepth /= modDepth then n.modDepth else -1
            }
      }

-- | ドラムの打点 → リズムパート R。音量の揺れが小さければ (mkPart と同じ基準)、全部パートの音量にする
mkRhythmPart :: Array Hit -> SM.Part
mkRhythmPart hits =
  let
    vol = mostCommon (map _.vol hits) Mml.defaultVol
    near = toN (A.length (A.filter (\n -> absI (n.vol - vol) <= volumeJitter) hits)) / toN (max 1 (A.length hits))
    p0 = SM.newPart "R" true 0
  in
    p0 { vol = vol, notes = map (\h -> (SM.mkNote h.tick h.len (-1) h.drum) { vol = if near >= uniformVolumeRatio || h.vol == vol then -1 else h.vol }) hits }

-- | チャンネル 1 つ分の音を、和音 (同時に始まり同じ長さ) ごとにまとめ、重なる音は別のレーンへ。
-- |   1. 開始と長さを、格子と音価にそろえる (下の q)
-- |        次の音の始まりまでの隙間が小さい (16 分音符以下か、間隔の 4 分の 1 以下) なら、そこまで伸ばす。
-- |        そうでなければ、実際の長さに近い単純な音価にする
-- |   2. 1 音ずつレーンに置く (下の place)
-- |        同じ時刻に始まり同じ長さのレーンがあれば和音にする (maxMidiChord 音まで)。
-- |        無ければ、空いているレーンのうち直前の音の高さが一番近いところへ置く。
-- |        空きも無ければ、レーンを増やす
melodicLanes :: Array RawNote -> Array (Array QNote)
melodicLanes list =
  let
    starts = A.sort (A.nub (map (\n -> snap n.start) list))
    -- 音の長さを決める: 次の音の始まりまでの隙間が小さければ詰める (スタッカート気味の演奏データを読みやすくする)
    q = list <#> \n ->
      let
        s = snap n.start
        raw = max 1.0 (n.end - n.start)
        e0 = max (s + gridStraight) (snap n.end)
        nx = A.find (_ > s) starts
        e = case nx of
          Just x | e0 < x && x - e0 <= max legatoGap ((x - s) * legatoGapRatio) -> x
          _ ->
            -- 演奏データは楽譜の音価より短いことが多いので、単純な音価 (付点なし → 付点 → 3 連) のうち
            -- 実際の長さが minLenRatio〜maxLenRatio 倍に収まり、次の音にかからない最初のものに寄せる
            case A.find (\l -> raw / l >= minLenRatio && raw / l <= maxLenRatio && (case nx of
                Nothing -> true
                Just x -> s + l <= x)) niceLens of
              Just c -> s + c
              Nothing -> e0
      in
        { tick: s, len: e - s, note: n.note, vol: n.vol, patch: n.program, pan: n.pan, modDepth: n.modDepth }
    -- レーンは、置いた音 (notes) と、直前に置いた音の開始・長さ・高さ、その和音の音数、鳴り終わる時刻を持つ
    place lanes n =
      let
        sameChord = A.findIndex (\l -> l.lastTick == n.tick && l.lastLen == n.len && l.chordSize < maxMidiChord) lanes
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

-- ================================================================== 書き出し

-- | 可変長の数のバイト列 (読み込みの vlq の逆。負の数は 0 にする)
vlqBytes :: Number -> Array Int
vlqBytes v0 =
  let
    v = max 0 (truncI (N.round v0))
    go x acc = if x == 0 then acc else go (shr x 7) (A.cons ((x .&. 0x7f) .|. 0x80) acc)
  in
    go (shr v 7) [ v .&. 0x7f ]

-- | 書き出すイベント 1 つ。order は同じ時刻の中の順番で、小さいものが先になる:
-- | 0 テンポ・拍子・トラック名など → 1 ノートオフ → 1.4 音量 → 1.5 音色・定位 → 2 ノートオン
type TEv = { tick :: Number, order :: Number, bytes :: Array Int }

-- | トラック 1 つ分のイベントを時刻順に並べて、SMF のトラックのバイト列にする
-- | (時間差 + イベントの並びで、最後にトラックの終わり FF 2F 00 を付ける)
trackBytes :: Array TEv -> Array Int
trackBytes events =
  let
    sorted = sortWithImpl (\a b -> if a.tick /= b.tick then a.tick - b.tick else a.order - b.order) events
    -- 直前のイベントとの時間差を付ける (1 つずつ後ろへ足すと長い曲で遅いので、まとめて連結する)
    chunks = A.zipWith (\e prev -> vlqBytes (e.tick - prev) <> e.bytes) sorted (A.cons 0.0 (map _.tick sorted))
  in
    A.concat chunks <> vlqBytes 0.0 <> [ statusMeta, metaEndOfTrack, 0x00 ]

-- | メタイベント (FF タイプ 長さ データ) のバイト列
metaBytes :: Int -> Array Int -> Array Int
metaBytes typ dat = [ statusMeta, typ ] <> vlqBytes (toN (A.length dat)) <> dat

-- | MML のテキストから SMF (MIDI ファイル) のバイト列を作る (MIDI の書き出し)。
-- | gmOf は音色番号 → GM のプログラム番号。コンパイルしたイベントを MIDI のノートオン・オフにする。
-- |   - フォーマット 1。分解能は MML と同じ 48 なので、時刻はそのまま使える
-- |   - トラック 0 はテンポ・拍子・調だけで、その後ろに MML のトラックを 1 本ずつ並べる
-- | errors は MML のコンパイルのエラー (読めた部分は書き出す)
fromMML :: String -> (Int -> Int) -> { bytes :: Array Int, errors :: Array String }
fromMML text gmOf =
  let
    res = Mml.compile text
    meter = fromMaybe SM.defaultMeter (SM.meterOf text)
    key = fromMaybe 0 (SM.keyOf text)
    -- 0 番トラック: テンポ・拍子・調
    -- 拍子 (分母は 2 の何乗か)、調 (♯ の数と長調)、テンポ (4 分音符のマイクロ秒)
    cond =
      [ { tick: 0.0, order: 0.0, bytes: metaBytes metaTimeSig [ meter.num, truncI (N.round (N.log (toN meter.den) / N.ln2)), clocksPerClick, thirtySecondsPerQuarter ] }
      , { tick: 0.0, order: 0.0, bytes: metaBytes metaKeySig [ key .&. 0xff, 0 ] }
      ] <> map (\t -> let us = truncI (N.round (usPerMinute / t.bpm)) in { tick: N.round t.tick, order: 0.0, bytes: metaBytes metaTempo [ shr us 16 .&. 0xff, shr us 8 .&. 0xff, us .&. 0xff ] }) res.tempos
    chOfName = channelsFor (A.filter (not <<< _.rhythm) res.tracks)
    trackEvs t = A.cons { tick: 0.0, order: 0.0, bytes: metaBytes metaTrackName (utf8Bytes (if t.rhythm then "R (Drums)" else t.name)) }
      (if t.rhythm then drumEvents t else melodyEvents gmOf (fromMaybe 0 (Map.lookup t.name chOfName)) t)
    chunks = A.cons (trackBytes cond) (map (trackBytes <<< trackEvs) res.tracks)
    u32be v = [ zshr v 24 .&. 0xff, zshr v 16 .&. 0xff, zshr v 8 .&. 0xff, v .&. 0xff ]
    u16be v = [ shr v 8 .&. 0xff, v .&. 0xff ]
    header = utf8Bytes "MThd" <> u32be 6 <> u16be 1 <> u16be (A.length chunks) <> u16be Mml.tpq
    body = A.concatMap (\c -> utf8Bytes "MTrk" <> u32be (A.length c) <> c) chunks
  in
    { bytes: header <> body, errors: res.errors }

-- | メロディのトラックの MIDI チャンネル (ドラムのチャンネルは使わない)。チャンネルの数以下ならトラックごと、
-- | それ以上は同じ音色をまとめる (音色は各トラックの最初の音のもの。それでも超えたら、順に使い回す)。返り値はトラック名 → チャンネル
channelsFor :: Array Mml.Track -> Map.Map String Int
channelsFor melodic =
  if A.length melodic <= A.length chans then Map.fromFoldable (A.mapWithIndex (\i t -> Tuple t.name (fromMaybe 0 (A.index chans i))) melodic)
  else (foldl step { byPatch: Map.empty, m: Map.empty } melodic).m
  where
  chans = A.filter (_ /= drumChannel) (A.range 0 (midiChannels - 1))
  step acc t =
    let p = fromMaybe 0 (_.patch <$> A.head t.notes)
    in case Map.lookup p acc.byPatch of
      Just c -> acc { m = Map.insert t.name c acc.m }
      Nothing ->
        let c = fromMaybe 0 (A.index chans (Map.size acc.byPatch `mod` A.length chans))
        in { byPatch: Map.insert p c acc.byPatch, m: Map.insert t.name c acc.m }

-- | 音量 (1〜maxVol) → ベロシティ。maxVol が 127。読み込みの dbOf の逆で、音量 1 段が volStepDb になる
velOf :: Int -> Int
velOf vol = clampI 1 maxNote (truncI (N.round (toN maxNote * N.pow 10.0 (toN (vol - Mml.maxVol) * Mml.volStepDb / velocityDbPerDecade))))

-- | リズムトラックのイベント (ドラムのチャンネル)。
-- | ドラムは長さに意味がないので、ノートオフは遅くとも 16 分音符の後に送る
drumEvents :: Mml.Track -> Array TEv
drumEvents t = A.concatMap (\n ->
  let
    note = drumToGM (fromMaybe 'S' (SCU.charAt n.drum Mml.drums))
    on = N.round n.tick
  in
    [ { tick: on, order: 2.0, bytes: [ statusNoteOn .|. drumChannel, note, velOf n.vol ] }
    , { tick: on + toN (max 1 (min (truncI (N.round n.gate)) maxDrumTicks)), order: 1.0, bytes: [ statusNoteOff .|. drumChannel, note, 0 ] }
    ]) t.notes

-- | メロディのトラックのイベント。音色・定位・ビブラートは、直前の音から変わったときだけ送る。
-- | 先頭でチャンネル音量 (CC7) を defaultChannelVolume にする。音符のないトラックには、音色 0 を入れておく
melodyEvents :: (Int -> Int) -> Int -> Mml.Track -> Array TEv
melodyEvents gmOf ch t =
  A.concat (A.zipWith events t.notes (A.cons Nothing (map Just t.notes)))
    <> (if maybe (-1) (gmOf <<< _.patch) (A.last t.notes) < 0 then [ { tick: 0.0, order: 1.5, bytes: [ statusProgram .|. ch, 0 ] } ] else [])
    <> [ { tick: 0.0, order: 1.4, bytes: [ statusControl .|. ch, ccVolume, defaultChannelVolume ] } ]
  where
  events n prev =
    let
      on = N.round n.tick
      g = gmOf n.patch
      program = if g /= maybe (-1) (gmOf <<< _.patch) prev then [ { tick: on, order: 1.5, bytes: [ statusProgram .|. ch, g .&. 0x7f ] } ] else []
      pan = if n.pan /= maybe (-1) _.pan prev then [ { tick: on, order: 1.5, bytes: [ statusControl .|. ch, ccPan, n.pan .&. 0x7f ] } ] else []
      modulation = if n.modDepth /= maybe 0 _.modDepth prev then [ { tick: on, order: 1.5, bytes: [ statusControl .|. ch, ccModulation, n.modDepth .&. 0x7f ] } ] else []
    in
      program <> pan <> modulation <>
        [ { tick: on, order: 2.0, bytes: [ statusNoteOn .|. ch, n.note, velOf n.vol ] }
        , { tick: max (on + 1.0) (N.round (n.tick + n.gate)), order: 1.0, bytes: [ statusNoteOff .|. ch, n.note, 0 ] }
        ]
