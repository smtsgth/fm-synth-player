-- | アプリの状態 (Env) とトラック表示の型
module App.Env where

import Prelude

import App.Bank (jsBank, loadBank, preset, storageKey, stringifyBank)
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as S
import Data.Tuple (Tuple)
import Effect (Effect)
import Effect.Ref as Ref
import Mml as Mml
import Presets (Patch)
import Web.Dom as D

type TrackView =
  { name :: String
  , color :: String
  , rhythm :: Boolean
  , elPatch :: D.Element
  , elIcon :: D.Element
  , elNote :: D.Element
  , elMeter :: D.Element
  , st :: Ref.Ref TrackState
  }

type TrackState =
  { label :: Maybe String, midi :: Maybe Int, notes :: Map.Map Int Int, level :: Number, patch :: Maybe Int, iconKey :: String, ptext :: String, ntext :: String, meter :: Int }

-- | パートの状態の初期値 (何も鳴っていない)。
-- | label 画面に出す音名、midi 一番低い鳴っている音、notes ボイス → 音、level メーターの値、
-- | patch 音色番号、iconKey/ptext/ntext/meter は前回画面に書いた値 (変わったときだけ書き換えるための記憶)
emptyTrackState :: TrackState
emptyTrackState = { label: Nothing, midi: Nothing, notes: Map.empty, level: 0.0, patch: Nothing, iconKey: "", ptext: "", ntext: "-", meter: -1 }

data HeldKey = KNote Int | KPad Int | KPreview Int

derive instance Eq HeldKey
derive instance Ord HeldKey

-- | 鳴っているメロディの音 1 つ (同時発音数の制限で、古い音から切るために使う)
-- | start は発音の時刻、muted は他の音に奪われて消音済みか (そのボイスの本来の消音は送らない)
type PolyNote = { start :: Number, muted :: Boolean }

type Env =
  { bank :: Ref.Ref (Array Patch)
  , curPatch :: Ref.Ref Int
  , clipboard :: Ref.Ref (Maybe Patch)
  , saveTimer :: Ref.Ref Int
  -- プレイヤー
  , song :: Ref.Ref (Maybe Mml.Song)
  , playing :: Ref.Ref Boolean
  , startTime :: Ref.Ref Number
  , cursor :: Ref.Ref Int
  , loopOffset :: Ref.Ref Number
  , timer :: Ref.Ref Int
  , uiQueue :: Ref.Ref (Array { time :: Number, ev :: Mml.Event })
  -- 同時発音数の制限用: 鳴っているメロディのボイス → 発音の時刻と、奪われて消音済みか
  , polyState :: Ref.Ref (Map.Map Int PolyNote)
  , tracks :: Ref.Ref (Array TrackView)
  -- 音色エディタ
  , updaters :: Ref.Ref (Array (Effect Unit))
  -- 鍵盤
  , held :: Ref.Ref (Map.Map HeldKey Int)
  , voiceLastUse :: Ref.Ref (Map.Map Int Int)
  , useCounter :: Ref.Ref Int
  , kbdOctave :: Ref.Ref Int
  , keyEls :: Ref.Ref (Array (Tuple Int D.Element))
  , pcHeld :: Ref.Ref (Map.Map String Int)
  , lastKeyState :: Ref.Ref (Map.Map Int String)
  , previewSeq :: Ref.Ref Int
  -- 曲
  , songDirty :: Ref.Ref Boolean
  , saveSongTimer :: Ref.Ref Int
  , lastSel :: Ref.Ref String
  , songLoaded :: Ref.Ref (Array (Effect Unit))
  -- 曲が最後まで鳴り終わったときに呼ぶ (曲リストの次の曲へ進む)
  , onEnd :: Ref.Ref (Effect Unit)
  }

-- | PC キー下段の最初のオクターブ (最低音は C3)
defaultKbdOctave :: Int
defaultKbdOctave = 3

-- | 音色バンクの保存を、最後の編集から待つ時間 (ミリ秒)
saveDelayMs :: Int
saveDelayMs = 300

-- | アプリの状態をすべて作る (音色バンクを読み込み、Ref を初期化する)
newEnv :: Effect Env
newEnv = do
  b <- loadBank
  bank <- Ref.new b
  curPatch <- Ref.new 0
  clipboard <- Ref.new Nothing
  saveTimer <- Ref.new 0
  song <- Ref.new Nothing
  playing <- Ref.new false
  startTime <- Ref.new 0.0
  cursor <- Ref.new 0
  loopOffset <- Ref.new 0.0
  timer <- Ref.new 0
  uiQueue <- Ref.new []
  polyState <- Ref.new Map.empty
  tracks <- Ref.new []
  updaters <- Ref.new []
  held <- Ref.new Map.empty
  voiceLastUse <- Ref.new Map.empty
  useCounter <- Ref.new 0
  kbdOctave <- Ref.new defaultKbdOctave
  keyEls <- Ref.new []
  pcHeld <- Ref.new Map.empty
  lastKeyState <- Ref.new Map.empty
  previewSeq <- Ref.new 0
  songDirty <- Ref.new false
  saveSongTimer <- Ref.new 0
  lastSel <- Ref.new "0"
  songLoaded <- Ref.new []
  onEnd <- Ref.new (pure unit)
  pure
    { bank, curPatch, clipboard, saveTimer, song, playing, startTime, cursor, loopOffset, timer, uiQueue, polyState, tracks, updaters
    , held, voiceLastUse, useCounter, kbdOctave, keyEls, pcHeld, lastKeyState, previewSeq, songDirty, saveSongTimer, lastSel, songLoaded, onEnd
    }

-- | 番号の音色を返す (範囲外なら Nothing)
getPatch :: Env -> Int -> Effect (Maybe Patch)
getPatch env i = A.index <$> Ref.read env.bank <@> i

-- | いま選んでいる音色 (無ければ初期値)
curPatchOf :: Env -> Effect Patch
curPatchOf env = do
  i <- Ref.read env.curPatch
  fromMaybe (preset i) <$> getPatch env i

-- | いま選んでいる音色を関数で書き換える
modifyCur :: Env -> (Patch -> Patch) -> Effect Unit
modifyCur env f = do
  i <- Ref.read env.curPatch
  Ref.modify_ (\b -> fromMaybe b (A.modifyAt i f b)) env.bank

-- | 音色バンクを localStorage に保存する。編集のたびに書くと重いので、最後の編集から saveDelayMs 後にまとめて書く
saveBank :: Env -> Effect Unit
saveBank env = do
  D.clearTimeout =<< Ref.read env.saveTimer
  t <- D.setTimeout saveDelayMs do
    b <- Ref.read env.bank
    void $ D.lsSet storageKey (stringifyBank false (jsBank b))
  Ref.write t env.saveTimer

-- | MML のエラーを画面に出す (無ければ欄を隠す)
showErrors :: Array String -> Effect Unit
showErrors list = do
  el <- D.qs "#mmlErrors"
  if A.null list then do
    D.setHidden el true
    D.setText el ""
  else do
    D.setHidden el false
    D.setText el (S.joinWith "\n" list)
