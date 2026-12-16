-- | オーディオグラフと音源ワークレット (Synth.Worklet) への接続
-- | ワークレットは別に束ねた JS をビルド時に文字列として埋め込み (Synth.Source)、Blob URL から読み込む。
-- | こうすると index.html をファイルとして直接開いた (file://) 場合でも動く。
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
import Effect (Effect)
import Effect.Aff (Aff, runAff_)
import Effect.Class (liftEffect)
import Effect.Exception (message)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Partial.Unsafe (unsafePartial)
import Presets (Patch)
import Synth.Buf (loop, toIdx)
import Synth.Source (workletSource)
import Synth.Types (Msg(..))
import Synth.Types as T
import Unsafe.Coerce (unsafeCoerce)
import Web.Audio as W
import Web.Dom (Blob)
import Web.Dom as D

-- | ワークレットへ送るイベント。t はサンプルフレーム (0 は即時)。WAV 書き出しでは秒
type EngineEvent = T.EngineEvent

-- | 準備の状態: 待っている処理がある / できた / 失敗した
data Status = Waiting (Array (Effect Unit)) | Ready | Failed

type Live =
  { ctx :: W.Context, status :: Status, node :: Maybe W.Node, master :: Maybe W.Node, analyser :: Maybe W.Node }

-- | 始めた音声 (まだなら Nothing)
live :: Ref (Maybe Live)
live = unsafePerformEffect (Ref.new Nothing)

workletUrl :: Ref (Maybe String)
workletUrl = unsafePerformEffect (Ref.new Nothing)

scopeBuf :: Float32Array
scopeBuf = unsafePerformEffect (TA.empty 2048)

getWorkletUrl :: Effect String
getWorkletUrl = Ref.read workletUrl >>= case _ of
  Just u -> pure u
  Nothing -> do
    u <- D.textBlobUrl workletSource "text/javascript"
    Ref.write (Just u) workletUrl
    pure u

-- | ワークレット → マスター音量 → コンプレッサー
buildGraph :: forall opts. W.Context -> opts -> Number -> Aff { node :: W.Node, master :: W.Node, out :: W.Node }
buildGraph ctx opts gain = do
  url <- liftEffect getWorkletUrl
  W.addModule ctx url
  liftEffect do
    node <- W.newWorkletNode ctx "fm-synth" 2 opts
    master <- W.newGain ctx
    W.setValue (W.gainParam master) gain
    comp <- W.newCompressor ctx
    let set name = W.setValue (W.compressorParam comp name)
    set "threshold" (-10.0)
    set "knee" 8.0
    set "ratio" 4.0
    set "attack" 0.003
    set "release" 0.15
    W.connect node master
    W.connect master comp
    pure { node, master, out: comp }

-- | 音声を始める (済んでいれば再開)。準備ができたら onReady
ensure :: Effect (Array Patch) -> Effect Number -> Effect Unit -> (String -> Effect Unit) -> Effect Unit -> Effect Unit
ensure getPatches getGain onState onError onReady = Ref.read live >>= case _ of
  Just l -> do
    st <- W.state l.ctx
    when (st == "suspended") $ W.resume l.ctx
    case l.status of
      Ready -> onReady
      Waiting ws -> Ref.write (Just l { status = Waiting (A.snoc ws onReady) }) live
      Failed -> pure unit
  Nothing -> do
    ctx <- W.newAudioContext
    Ref.write (Just { ctx, status: Waiting [ onReady ], node: Nothing, master: Nothing, analyser: Nothing }) live
    W.onStateChange ctx onState
    patches <- getPatches
    gain <- getGain
    let
      start = do
        g <- buildGraph ctx { patches } gain
        liftEffect do
          an <- W.newAnalyser ctx 2048
          W.connect g.out an
          W.connect an (W.destination ctx)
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

postMsg :: Msg -> Effect Unit
postMsg msg = Ref.read live >>= \l -> for_ (l >>= _.node) \n -> W.postMessage n msg

currentTime :: Effect Number
currentTime = Ref.read live >>= maybe (pure 0.0) (W.currentTime <<< _.ctx)

sampleRate :: Effect Number
sampleRate = Ref.read live <#> maybe 44100.0 (W.sampleRate <<< _.ctx)

-- | AudioContext の状態 (まだ無ければ "none")
audioState :: Effect String
audioState = Ref.read live >>= maybe (pure "none") (W.state <<< _.ctx)

hasNode :: Effect Boolean
hasNode = Ref.read live <#> \l -> isJust (l >>= _.node)

setMasterGain :: Number -> Effect Unit
setMasterGain g = Ref.read live >>= \ml -> for_ ml \l -> for_ l.master \m -> do
  t <- W.currentTime l.ctx
  W.setTargetAtTime (W.gainParam m) g t 0.02

-- | オシロスコープ用の波形 (音声がまだなければ Nothing)
scopeData :: Effect (Maybe (Array Number))
scopeData = Ref.read live >>= \l -> case l >>= _.analyser of
  Nothing -> pure Nothing
  Just an -> do
    W.getFloatTimeDomainData an scopeBuf
    xs <- TA.toArray scopeBuf
    pure (Just (unsafeCoerce xs))

postEvents :: Array EngineEvent -> Effect Unit
postEvents evs = unless (A.null evs) $ postMsg (Events evs)

postPatch :: Int -> Patch -> Effect Unit
postPatch i p = postMsg (SetPatch i p)

postPatches :: Array Patch -> Effect Unit
postPatches = postMsg <<< SetPatches

postStop :: Array Int -> Effect Unit
postStop = postMsg <<< Stop

postPanic :: Effect Unit
postPanic = postMsg Panic

-- | WAV 書き出しのサンプルレート
wavRate :: Number
wavRate = 44100.0

-- | 曲全体を WAV にする (OfflineAudioContext で描いて 16bit PCM の Blob に)。
-- | events の t は秒、duration は曲の長さ (秒)、gain はマスター音量
renderWav :: Array Patch -> Array EngineEvent -> Number -> Number -> (Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
renderWav patches events duration gain onDone onError = runAff_ done do
  off <- liftEffect $ W.newOfflineContext 2 (toIdx (ceil ((duration + 2.0) * wavRate))) wavRate
  g <- buildGraph off { patches, events: events <#> \e -> e { t = round (e.t * wavRate) } } gain
  liftEffect $ W.connect g.out (W.destination off)
  buf <- W.startRendering off
  liftEffect $ encodeWav buf
  where
  done = case _ of
    Left e -> onError (message e)
    Right b -> onDone b

-- | 16bit PCM の WAV (リトルエンディアン、チャンネルを交互に並べる)
encodeWav :: W.AudioBuffer -> Effect Blob
encodeWav buf = do
  let
    ch = W.numberOfChannels buf
    n = W.bufferLength buf
    sr = toIdx (W.bufferSampleRate buf)
    size = n * ch * 2
  ab <- AB.empty (44 + size)
  header :: Int8Array <- TA.part ab 0 44
  _ <- TA.set header Nothing $ A.concat
    [ str "RIFF", u32 (36 + size), str "WAVE", str "fmt ", u32 16, u16 1, u16 ch
    , u32 sr, u32 (sr * ch * 2), u16 (ch * 2), u16 16, str "data", u32 size
    ]
  pcm :: Int16Array <- TA.part ab 22 (n * ch) -- 44 バイト目から
  chans <- traverse (W.getChannelData buf) (A.range 0 (ch - 1))
  _ <- forWithIndex chans \c xs ->
    loop 0 n \i -> do
      x <- unsafePartial (TA.unsafeAt xs i)
      let
        v = max (-1.0) (min 1.0 (unsafeCoerce x))
        o = i * ch + c
      TA.fill (toIdx (if v < 0.0 then v * 32768.0 else v * 32767.0)) o (o + 1) pcm
  pure (D.bufferBlob ab "audio/wav")
  where
  -- Int8Array に入れるので 128 以上の値は同じビット列の負数になる
  str s = toCharCode <$> toCharArray s
  u16 x = [ and x 255, and (shr x 8) 255 ]
  u32 x = [ and x 255, and (shr x 8) 255, and (shr x 16) 255, and (shr x 24) 255 ]
