-- | オーディオグラフと音源への接続。音源は、FM 音源のワークレット (Synth.Worklet) か、読み込んだ SoundFont (SoundFont.purs)
-- | ワークレットは別に束ねた JS をビルド時に文字列として埋め込み (Audio.js)、その文字列から作った URL で読み込む (loadWorklet)。
-- | 別のファイルを取りに行かないので、index.html をファイルとして直接開いた (file://) 場合でも動く。
-- | 前半は Web Audio API への薄い接続 (FFI。実体は Audio.js)、後半はそれを使うアプリ側の処理。
module Audio
  ( EngineEvent
  , ensure
  , postMsg
  , currentTime
  , sampleRate
  , audioState
  , hasNode
  , setMasterGain
  , scopeData
  , postEvents
  , postPatch
  , postPatches
  , postStop
  , postPanic
  , setSoundFont
  , wavRate
  , renderWav
  ) where

import Prelude

import Data.Array as A
import Data.ArrayBuffer.ArrayBuffer as AB
import Data.ArrayBuffer.Typed as TA
import Data.ArrayBuffer.Types (Float32Array, Int16Array, Int8Array)
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Int.Bits (and, shr)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Number (ceil, round)
import Data.String.CodeUnits (toCharArray)
import Data.Traversable (for_, traverse)
import Data.TraversableWithIndex (forWithIndex)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Aff (Aff, catchError, runAff_, throwError)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import Effect.Exception (message)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import SoundFont as SF
import Partial.Unsafe (unsafePartial)
import Presets (Patch)
import Synth.Types (Msg(..), loop, processorName, toIdx)
import Synth.Types as T
import Unsafe.Coerce (unsafeCoerce)
import Web.Dom (Blob)
import Web.Dom as D
import UiText as Txt

-- ================================================================== Web Audio API の接続 (実体は Audio.js)

-- | AudioContext か OfflineAudioContext
foreign import data Context :: Type
foreign import data Node :: Type
foreign import data Param :: Type
foreign import data AudioBuffer :: Type

foreign import newAudioContext :: Effect Context
-- | チャンネル数・長さ (サンプル)・サンプルレート
foreign import newOfflineContext :: Int -> Int -> Number -> Effect Context
foreign import ctxState :: Context -> Effect String
foreign import resume :: Context -> Effect Unit
foreign import onStateChange :: Context -> Effect Unit -> Effect Unit
foreign import ctxTime :: Context -> Effect Number
foreign import ctxSampleRate :: Context -> Number
foreign import destination :: Context -> Node
foreign import connect :: Node -> Node -> Effect Unit
foreign import addModuleImpl :: Context -> String -> EffectFnAff Unit
-- | 入力なし・出力 1 つ (チャンネル数を指定) の AudioWorkletNode
foreign import newWorkletNode :: forall opts. Context -> String -> Int -> (String -> String) -> opts -> Effect Node
foreign import postMessage :: forall msg. Node -> msg -> Effect Unit
foreign import newGain :: Context -> Effect Node
foreign import gainParam :: Node -> Param
foreign import newCompressor :: Context -> Effect Node
-- | DynamicsCompressorNode の threshold・knee・ratio・attack・release
foreign import compressorParam :: Node -> String -> Param
foreign import setValue :: Param -> Number -> Effect Unit
-- | 値・開始時刻・時定数
foreign import setTargetAtTime :: Param -> Number -> Number -> Number -> Effect Unit
foreign import newAnalyser :: Context -> Int -> Effect Node
foreign import getFloatTimeDomainData :: Node -> Float32Array -> Effect Unit
foreign import startRenderingImpl :: Context -> EffectFnAff AudioBuffer
foreign import numberOfChannels :: AudioBuffer -> Int
foreign import bufferLength :: AudioBuffer -> Int
foreign import bufferSampleRate :: AudioBuffer -> Number
foreign import getChannelData :: AudioBuffer -> Int -> Effect Float32Array

-- | AudioWorklet のモジュールを読み込む
addModule :: Context -> String -> Aff Unit
addModule ctx url = fromEffectFnAff (addModuleImpl ctx url)

-- | OfflineAudioContext で描く
startRendering :: Context -> Aff AudioBuffer
startRendering = fromEffectFnAff <<< startRenderingImpl

-- | 音源ワークレットのソース (Synth.Worklet を別に束ねた JS)。ビルド時に文字列として埋め込まれる
foreign import workletSource :: String

-- ================================================================== 設定値

-- | 出力のチャンネル数 (ステレオ)。画面の再生と WAV 書き出しの両方で使う
outputChannels :: Int
outputChannels = 2

-- | 音声がまだ始まっていないときに返すサンプルレート
defaultSampleRate :: Number
defaultSampleRate = 44100.0

-- | オシロスコープ用に波形を読み出すサンプル数
scopeSize :: Int
scopeSize = 2048

-- | 出力にかけるコンプレッサー (DynamicsCompressorNode) の設定。重ねて鳴らしても音が割れないようにする
compressorSettings :: Array (String /\ Number)
compressorSettings =
  [ "threshold" /\ (-10.0) -- これより大きい音を抑える (dB)
  , "knee" /\ 8.0 -- 効き始めをなだらかにする幅 (dB)
  , "ratio" /\ 4.0 -- 抑える割合
  , "attack" /\ 0.003 -- 効き始めるまで (秒)
  , "release" /\ 0.15 -- 戻るまで (秒)
  ]

-- | マスター音量を変えるときの時定数 (秒)。急に変えるとプチッと鳴るので、少しかけて滑らかに変える
volumeSmoothing :: Number
volumeSmoothing = 0.02

-- | WAV の末尾に足す、余韻を入れるための時間 (秒)
wavTailSeconds :: Number
wavTailSeconds = 2.0

-- | WAV (PCM) の形式。ヘッダーの大きさと、1 サンプルのビット数
wavHeaderBytes :: Int
wavHeaderBytes = 44

bitsPerSample :: Int
bitsPerSample = 16

bytesPerSample :: Int
bytesPerSample = bitsPerSample / 8

-- | -1〜1 のサンプルを 16bit の整数にするときの倍率 (負の側は 1 大きい)
pcmPositiveScale :: Number
pcmPositiveScale = 32767.0

pcmNegativeScale :: Number
pcmNegativeScale = 32768.0

-- ================================================================== 音声グラフと音源の操作

-- | ワークレットへ送るイベント。t はサンプルフレーム (0 は即時)。WAV 書き出しでは秒
type EngineEvent = T.EngineEvent

-- | 準備の状態: 待っている処理がある / できた / 失敗した
data Status = Waiting (Array (Effect Unit)) | Ready | Failed

type Live =
  { ctx :: Context, status :: Status, node :: Maybe Node, master :: Maybe Node, analyser :: Maybe Node }

-- | 始めた音声 (まだなら Nothing)
live :: Ref (Maybe Live)
live = unsafePerformEffect (Ref.new Nothing)

-- | 音源ワークレットのコードの URL。読み込めたものを覚えておき、次 (WAV 書き出しなど) からはそれを使う
workletUrl :: Ref (Maybe String)
workletUrl = unsafePerformEffect (Ref.new Nothing)

-- | FM 音源のかわりに使う SoundFont と、画面の再生用の演奏状態 (Nothing なら FM 音源)。演奏状態は最初に鳴らすときに作る
soundFont :: Ref (Maybe { font :: SF.Font, player :: Maybe SF.Player })
soundFont = unsafePerformEffect (Ref.new Nothing)

-- | オシロスコープ用に波形を読み出すバッファ (毎フレーム使い回して割り当てを避ける)
scopeBuf :: Float32Array
scopeBuf = unsafePerformEffect (TA.empty scopeSize)

-- | 音源ワークレットのコードを読み込む。まず Blob URL を使い、だめなら data: URL (コードをそのまま書き込んだ URL) で読み直す。
-- | Chromium 系のブラウザ (Chrome・Edge など) は、ファイルとして直接開いたページ (file://) では、Blob URL のワークレットを読み込めない
-- | (data: URL なら読み込める)。公開サイトなど、ほかの場合は Blob URL で読み込める。
-- | 両方だめなら最初のエラーを出す。data: URL の方のエラー文には、URL、つまりコード全体が入ることがあり、画面に出せないため
loadWorklet :: Context -> Aff Unit
loadWorklet ctx = liftEffect (Ref.read workletUrl) >>= case _ of
  Just url -> addModule ctx url
  Nothing -> do
    blobUrl <- liftEffect (D.textBlobUrl workletSource mime)
    load blobUrl `catchError` \e -> load (D.textDataUrl workletSource mime) `catchError` \_ -> throwError e
  where
  mime = "text/javascript"
  load url = do
    addModule ctx url
    liftEffect (Ref.write (Just url) workletUrl)

-- | ワークレット → マスター音量 → コンプレッサー
buildGraph :: forall opts. Context -> opts -> Number -> Aff { node :: Node, master :: Node, out :: Node }
buildGraph ctx opts gain = do
  loadWorklet ctx
  liftEffect do
    node <- newWorkletNode ctx processorName outputChannels (\engine -> Txt.player.audioEngine { engine }) opts
    master <- newGain ctx
    setValue (gainParam master) gain
    comp <- newCompressor ctx
    for_ compressorSettings \(name /\ value) -> setValue (compressorParam comp name) value
    connect node master
    connect master comp
    pure { node, master, out: comp }

-- | 音声を始める (済んでいれば再開)。準備ができたら onReady
ensure :: Effect (Array Patch) -> Effect Number -> Effect Unit -> (String -> Effect Unit) -> Effect Unit -> Effect Unit
ensure getPatches getGain onState onError onReady = Ref.read live >>= case _ of
  Just l -> do
    st <- ctxState l.ctx
    when (st == "suspended") $ resume l.ctx
    case l.status of
      Ready -> onReady
      Waiting ws -> Ref.write (Just l { status = Waiting (A.snoc ws onReady) }) live
      Failed -> pure unit
  Nothing -> do
    ctx <- newAudioContext
    Ref.write (Just { ctx, status: Waiting [ onReady ], node: Nothing, master: Nothing, analyser: Nothing }) live
    onStateChange ctx onState
    patches <- getPatches
    gain <- getGain
    let
      start = do
        g <- buildGraph ctx { patches } gain
        liftEffect do
          an <- newAnalyser ctx scopeSize
          connect g.out an
          connect an (destination ctx)
          pure { g, an }
      -- 状態を決め、待っていた処理を返す
      finish status f = do
        ws <- Ref.read live <#> case _ of
          Just { status: Waiting ws } -> ws
          _ -> []
        Ref.modify_ (map \l -> f (l { status = status })) live
        pure ws
    start # runAff_ case _ of
      Left e -> do
        _ <- finish Failed identity
        onError (message e)
      Right { g, an } -> do
        ws <- finish Ready _ { node = Just g.node, master = Just g.master, analyser = Just an }
        onState
        for_ ws identity

-- | 音源ワークレットへメッセージを送る (音声がまだ始まっていなければ何もしない)
postMsg :: Msg -> Effect Unit
postMsg msg = Ref.read live >>= \l -> for_ (l >>= _.node) \n -> postMessage n msg

-- | AudioContext の現在時刻 (秒)。始まっていなければ 0。曲の再生位置はこれを基準にする
currentTime :: Effect Number
currentTime = Ref.read live >>= maybe (pure 0.0) (ctxTime <<< _.ctx)

-- | AudioContext のサンプルレート (始まっていなければ defaultSampleRate)
sampleRate :: Effect Number
sampleRate = Ref.read live <#> maybe defaultSampleRate (ctxSampleRate <<< _.ctx)

-- | AudioContext の状態 (まだ無ければ "none")
audioState :: Effect String
audioState = Ref.read live >>= maybe (pure "none") (ctxState <<< _.ctx)

-- | 音源ワークレットが使える状態か
hasNode :: Effect Boolean
hasNode = Ref.read live <#> \l -> isJust (l >>= _.node)

-- | マスター音量を変える (volumeSmoothing 秒の時定数で滑らかに)
setMasterGain :: Number -> Effect Unit
setMasterGain g = Ref.read live >>= \ml -> for_ ml \l -> for_ l.master \m -> do
  t <- ctxTime l.ctx
  setTargetAtTime (gainParam m) g t volumeSmoothing

-- | オシロスコープ用の波形 (音声がまだなければ Nothing)。
-- | 返す配列は使い回すので、次に呼ぶまでに読むこと
scopeData :: Effect (Maybe Float32Array)
scopeData = Ref.read live >>= \l -> case l >>= _.analyser of
  Nothing -> pure Nothing
  Just an -> do
    getFloatTimeDomainData an scopeBuf
    pure (Just scopeBuf)

-- | 音源を切り替える (Nothing は FM 音源)。鳴っている音はすべて止める
setSoundFont :: Maybe SF.Font -> Effect Unit
setSoundFont font = do
  postPanic
  Ref.write (font <#> \f -> { font: f, player: Nothing }) soundFont

-- | SoundFont を使っていて音声が始まっていれば、演奏状態を用意して k を呼ぶ
withPlayer :: (SF.Player -> Context -> Node -> Effect Unit) -> Effect Unit
withPlayer k = do
  msf <- Ref.read soundFont
  ml <- Ref.read live
  case msf, ml of
    Just sf, Just { ctx, master: Just master } -> do
      player <- case sf.player of
        Just p -> pure p
        Nothing -> do
          p <- SF.newPlayer sf.font true
          Ref.write (Just sf { player = Just p }) soundFont
          pure p
      k player ctx master
    _, _ -> pure unit

-- | 発音・消音の予約を送る (空なら送らない)
postEvents :: Array EngineEvent -> Effect Unit
postEvents evs = unless (A.null evs) do
  Ref.read soundFont >>= case _ of
    Nothing -> postMsg (Events evs)
    Just _ -> withPlayer \player ctx master -> do
      now <- ctxTime ctx
      -- イベントの時刻はサンプルフレーム (0 はすぐ)
      SF.play player ctx master now (\e -> e.t / ctxSampleRate ctx) evs

-- | 音色 1 つの更新を送る (鳴っている音にも反映される)
postPatch :: Int -> Patch -> Effect Unit
postPatch i p = postMsg (SetPatch i p)

-- | 音色の全部を入れ替える
postPatches :: Array Patch -> Effect Unit
postPatches = postMsg <<< SetPatches

-- | 指定したボイスの予約を捨て、鳴っている音をリリースへ (曲の停止)
postStop :: Array Int -> Effect Unit
postStop voices = do
  postMsg (Stop voices)
  withPlayer \player ctx _ -> do
    now <- ctxTime ctx
    SF.stopVoices player now (\v -> A.elem v voices)

-- | 全ボイスを即座に止め、予約もすべて捨てる
postPanic :: Effect Unit
postPanic = do
  postMsg Panic
  withPlayer \player _ _ -> SF.panic player

-- | WAV 書き出しのサンプルレート
wavRate :: Number
wavRate = defaultSampleRate

-- | 曲全体を WAV にする (OfflineAudioContext で描いて 16bit PCM の Blob に)。
-- | events の t は秒、duration は曲の長さ (秒)、gain はマスター音量
renderWav :: Array Patch -> Array EngineEvent -> Number -> Number -> (Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
renderWav patches events duration gain onDone onError = runAff_ done do
  off <- liftEffect $ newOfflineContext outputChannels (toIdx (ceil ((duration + wavTailSeconds) * wavRate))) wavRate
  sf <- liftEffect $ Ref.read soundFont
  let engineEvents = if isJust sf then [] else events <#> \e -> e { t = round (e.t * wavRate) }
  g <- buildGraph off { patches, events: engineEvents } gain
  liftEffect do
    connect g.out (destination off)
    for_ sf \{ font } -> SF.render font off g.master duration events
  buf <- startRendering off
  liftEffect $ encodeWav buf
  where
  done = case _ of
    Left e -> onError (message e)
    Right b -> onDone b

-- | 16bit PCM の WAV (リトルエンディアン、チャンネルを交互に並べる)
encodeWav :: AudioBuffer -> Effect Blob
encodeWav buf = do
  let
    ch = numberOfChannels buf
    n = bufferLength buf
    sr = toIdx (bufferSampleRate buf)
    frameBytes = ch * bytesPerSample -- 1 サンプル時刻ぶん (全チャンネル) のバイト数
    size = n * frameBytes
  ab <- AB.empty (wavHeaderBytes + size)
  header :: Int8Array <- TA.part ab 0 wavHeaderBytes
  -- RIFF の大きさは、先頭の 8 バイト ("RIFF" とこの値) を除いた残り。fmt チャンクは 16 バイト、形式 1 は PCM
  _ <- TA.set header Nothing $ A.concat
    [ str "RIFF", u32 (wavHeaderBytes - 8 + size), str "WAVE", str "fmt ", u32 16, u16 1, u16 ch
    , u32 sr, u32 (sr * frameBytes), u16 frameBytes, u16 bitsPerSample, str "data", u32 size
    ]
  pcm :: Int16Array <- TA.part ab (wavHeaderBytes / bytesPerSample) (n * ch) -- ヘッダーの次から (位置は 2 バイト単位)
  chans <- traverse (getChannelData buf) (A.range 0 (ch - 1))
  _ <- forWithIndex chans \c xs ->
    loop 0 n \i -> do
      x <- unsafePartial (TA.unsafeAt xs i)
      let
        v = max (-1.0) (min 1.0 (unsafeCoerce x))
        o = i * ch + c
      TA.fill (toIdx (if v < 0.0 then v * pcmNegativeScale else v * pcmPositiveScale)) o (o + 1) pcm
  pure (D.bufferBlob ab "audio/wav")
  where
  -- Int8Array に入れるので 128 以上の値は同じビット列の負数になる
  str s = toCharCode <$> toCharArray s
  u16 x = [ and x 255, and (shr x 8) 255 ]
  u32 x = [ and x 255, and (shr x 8) 255, and (shr x 16) 255, and (shr x 24) 255 ]
