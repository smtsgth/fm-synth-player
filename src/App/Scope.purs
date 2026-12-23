-- | オシロスコープ (毎フレーム描く)
-- |
-- | 毎フレームの負荷を小さくするため、
-- | - canvas の大きさは ResizeObserver で変わったときだけ測る (毎フレーム測るとレイアウト計算が起きる)
-- | - 波形は Float32Array のまま読み、描く x の数だけ取り出す
-- | - 無音が続いている間は描き直さない
module App.Scope (Scope, newScope, drawScope) where

import Prelude

import Audio as Au
import Data.ArrayBuffer.Typed as TA
import Data.ArrayBuffer.Types (Float32Array)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number as N
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Partial.Unsafe (unsafePartial)
import Synth.Buf (loop)
import Unsafe.Coerce (unsafeCoerce)
import Util (toN, truncI)
import Web.Canvas as C
import Web.Dom as D

type Scope =
  { cv :: D.Element
  , g :: C.Ctx
  -- canvas の CSS 上の大きさ (ResizeObserver で更新)
  , css :: Ref { w :: Number, h :: Number }
  -- 前に描いたときの画素の大きさ
  , drawn :: Ref { w :: Int, h :: Int }
  -- 前に描いたのが無音 (平らな線) か
  , flat :: Ref Boolean
  }

-- | 無音とみなす振幅
silence :: Number
silence = 1.0e-4

-- | オシロスコープを用意する。キャンバスの大きさが変わったら記憶を更新する (ここで測る方が毎フレーム測るより軽い)
newScope :: Effect Scope
newScope = do
  cv <- D.qs "#scope"
  g <- C.getContext cv
  w <- D.clientWidth cv
  h <- D.clientHeight cv
  css <- Ref.new { w, h }
  drawn <- Ref.new { w: 0, h: 0 }
  flat <- Ref.new false
  D.observeResize cv do
    w' <- D.clientWidth cv
    h' <- D.clientHeight cv
    Ref.write { w: w', h: h' } css
  pure { cv, g, css, drawn, flat }

-- | 配列の i 番目を読む (範囲外の確認なし。呼ぶ側が保証する)
sampleAt :: Float32Array -> Int -> Number
sampleAt b i = unsafeCoerce (unsafePerformEffect (unsafePartial (TA.unsafeAt b i)))

-- | 最大の振幅
peakOf :: Float32Array -> Effect Number
peakOf b = do
  m <- Ref.new 0.0
  loop 0 (TA.length b) \i -> do
    let a = N.abs (sampleAt b i)
    Ref.modify_ (max a) m
  Ref.read m

-- | 波形を 1 フレーム描く。音が無いとき (silence 未満) は線だけにして、無駄に描き直さない
drawScope :: Scope -> Effect Unit
drawScope sc = do
  dpr <- D.devicePixelRatio
  css <- Ref.read sc.css
  old <- Ref.read sc.drawn
  mb <- Au.scopeData
  peak <- case mb of
    Just b -> peakOf b
    Nothing -> pure 0.0
  wasFlat <- Ref.read sc.flat
  let
    wi = max 1 (truncI (N.round (css.w * dpr)))
    hi = max 1 (truncI (N.round (css.h * dpr)))
    resized = wi /= old.w || hi /= old.h
    isFlat = peak < silence
  unless (isFlat && wasFlat && not resized) do
    Ref.write { w: wi, h: hi } sc.drawn
    Ref.write isFlat sc.flat
    C.setCanvasSize sc.cv wi hi
    let
      g = sc.g
      w = toN wi
      h = toN hi
    C.clearRect g 0.0 0.0 w h
    C.setStroke g "rgba(0,0,0,0.10)"
    C.setLineWidth g 1.0
    C.beginPath g
    C.moveTo g 0.0 (h / 2.0)
    C.lineTo g w (h / 2.0)
    C.stroke g
    case mb of
      Nothing -> pure unit
      Just buf -> do
        let
          n = TA.length buf
          at i = sampleAt buf i
          span = n / 2
          -- 上向きにゼロを横切る所から描く (波形が止まって見えるように)
          findStart i
            | i >= n - span = 0
            | at (i - 1) < 0.0 && at i >= 0.0 = i
            | otherwise = findStart (i + 1)
        -- Ref に入れて一度だけ計算させる (let のままだと x ごとに計算し直される)
        start <- Ref.read =<< Ref.new (findStart 1)
        C.setStroke g "#0d9488"
        C.setLineWidth g (1.5 * dpr)
        C.beginPath g
        loop 0 wi \x -> do
          let
            v = at (start + Int.floor ((toN x / w) * toN span))
            y = h / 2.0 - v * (h / 2.0) * 0.9
          if x == 0 then C.moveTo g (toN x) y else C.lineTo g (toN x) y
        C.stroke g
