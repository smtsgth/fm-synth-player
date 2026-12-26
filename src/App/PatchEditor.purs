-- | 音色エディタ (パラメータ欄、アルゴリズム図、エンベロープ図) と、音色を選ぶダイアログ
module App.PatchEditor where

import Prelude

import App.Bank (ParamDef, bankFrom, defaultName, getGlobal, getOp, globalParams, isDrum, jsBank, maxNameLen, migrateOld, oldBankSize, opParams, preset, readBank, setGlobal, setOp, stringifyBank)
import App.Env (Env, curPatchOf, modifyCur, saveBank)
import Audio as Au
import Control.Monad.ST (for) as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as A
import Data.Array.ST as STA
import Data.Foldable (for_, maximum, minimum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.Traversable (traverse)
import Data.Number as N
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Effect (Effect, foreachE, forE)
import Effect.Ref as Ref
import Icons as Icons
import Presets (Op, Patch, algCount, algorithms, bankSize, drumFirst, drumKeys, familySize, middleC, offOp, opCount, presetBank, waveNoise)
import Synth.Types (attackCoef, dbPerSample, envMax, keyScaleBoost, releaseRate, stAttack, stDecay, stOff, stRelease, stSustain, sustainDb, totalLevelDb)
import Util (at, clampI, clampN, cssVar, fmtNum, toN, truncI)
import Web.Dom as D
import UiText as Txt


-- | パラメータ 1 行 (スライダー + 数値) を作る。スライダーを動かす・数値を直接入力すると get/set で音色に反映し、onPatchEdited で保存と音源への送信を行う。
-- | どこかで音色が変わったら表示を合わせられるように、更新関数を addUpdater で登録する
paramRow :: Env -> ParamDef -> (Int -> Patch -> Maybe Number) -> (Number -> Patch -> Patch) -> Effect D.Element
paramRow env def get set = do
  row <- D.createElement "label"
  D.setClassName row "prow"
  D.setTitle row def.tip
  name <- D.createElement "span"
  D.setClassName name "plabel"
  D.setText name def.label
  range <- D.createElement "input"
  D.setAttr range "type" "range"
  D.setAttr range "min" (fmtNum def.min)
  D.setAttr range "max" (fmtNum def.max)
  D.setAttr range "step" (fmtNum def.step)
  val <- D.createElement "span"
  D.setClassName val "pval mono"
  D.on range "input" \_ -> do
    v <- fromMaybe 0.0 <<< N.fromString <$> D.getValue range
    modifyCur env (set v)
    D.setText val (def.fmt v)
    onPatchEdited env
  -- ダブルクリックで数値を直接入力
  D.on val "dblclick" \e -> do
    D.preventDefault e
    cur <- D.getValue range
    ans <- D.prompt (Txt.patchEditor.paramPrompt { label: def.label, min: fmtNum def.min, max: fmtNum def.max }) cur
    case N.fromString =<< toMaybe ans of
      Just v | N.isFinite v -> do
        D.setValue range (fmtNum (clampN def.min def.max v))
        D.dispatch range "input"
      _ -> pure unit
  D.appendChild row name
  D.appendChild row range
  D.appendChild row val
  for_ def.unit \u -> do
    us <- D.createElement "span"
    D.setClassName us "punit"
    D.setText us u
    D.appendChild row us
  addUpdater env do
    i <- Ref.read env.curPatch
    p <- curPatchOf env
    let v = get i p
    when def.drum $ D.setHidden row (isNothing v)
    for_ v \x -> do
      D.setValue range (fmtNum x)
      D.setText val (def.fmt x)
  pure row

-- | 音色が変わったときに呼ぶ更新関数を登録する
addUpdater :: Env -> Effect Unit -> Effect Unit
addUpdater env u = Ref.modify_ (_ `A.snoc` u) env.updaters

-- | 音色エディタの画面を作る (ALG の選択、全体のパラメータ、4 つのオペレータの行)。値の表示は refreshEditor で現在の音色に合わせる
buildEditor :: Env -> Effect Unit
buildEditor env = do
  algSel <- D.qs "#alg"
  forE 0 algCount \a -> D.addOption algSel (show a) (show a)
  D.on algSel "change" \_ -> do
    v <- D.getValue algSel
    modifyCur env (_ { alg = fromMaybe 0 (Int.fromString v) })
    onPatchEdited env
  addUpdater env do
    p <- curPatchOf env
    D.setValue algSel (show p.alg)
  gp <- D.qs "#gparams"
  for_ globalParams \def -> D.appendChild gp =<< paramRow env def (getGlobal def.key) (setGlobal def.key)
  ops <- D.qs "#ops"
  forE 0 opCount \i -> do
    col <- D.createElement "div"
    D.setClassName col "op"
    D.setHTML col ("<div class=\"ophead\"><span class=\"opname\">OP" <> show (i + 1) <> "</span><span class=\"oprole\"></span>"
      <> "<label class=\"check am\" title=\"" <> Txt.patchEditor.amTip <> "\"><input type=\"checkbox\"> AM</label></div>"
      <> "<canvas class=\"env\"></canvas>"
      <> "<label class=\"prow wave\" title=\"" <> Txt.patchEditor.waveTip <> "\"><span class=\"plabel\">" <> Txt.patchEditor.wave <> "</span><select></select></label>")
    waveSel <- fromMaybe col <<< toMaybe <$> D.qsIn col ".wave select"
    forWithIndex_ Txt.names.waves \k w -> D.addOption waveSel w (show k)
    let modOp f = modifyCur env \p -> p { ops = fromMaybe p.ops (A.modifyAt i f p.ops) }
    let opOf p = fromMaybe offOp (A.index p.ops i)
    D.on waveSel "change" \_ -> do
      v <- D.getValue waveSel
      modOp (_ { wave = fromMaybe 0 (Int.fromString v) })
      onPatchEdited env
    addUpdater env do
      p <- curPatchOf env
      D.setValue waveSel (show (opOf p).wave)
    for_ opParams \def ->
      D.appendChild col =<< paramRow env def (\_ p -> Just (getOp def.key (opOf p)))
        (\v p -> p { ops = fromMaybe p.ops (A.modifyAt i (setOp def.key (truncI v)) p.ops) })
    am <- fromMaybe col <<< toMaybe <$> D.qsIn col ".am input"
    D.on am "change" \_ -> do
      c <- D.getChecked am
      modOp (_ { am = c })
      onPatchEdited env
    addUpdater env do
      p <- curPatchOf env
      D.setChecked am (opOf p).am
    D.appendChild ops col

-- | 音色の選択欄に出す名前 (メロディは "@番号 名前"、ドラムは "R:文字 名前")
patchLabel :: Array Patch -> Int -> String
patchLabel bank i =
  let nm = maybe "" _.name (A.index bank i)
  in if isDrum i then "R:" <> SCU.slice (i - drumFirst) (i - drumFirst + 1) drumKeys <> "  " <> nm else "@" <> show i <> "  " <> nm

-- | 音色の選択欄の中身を、いまのバンクの名前で作り直す
refreshPatchSelect :: Env -> Effect Unit
refreshPatchSelect env = do
  sel <- D.qs "#patchSelect"
  D.setHTML sel ""
  bank <- Ref.read env.bank
  forWithIndex_ Txt.names.patchFamilies \f fam -> do
    let first = f * familySize
    g <- D.addOptGroup sel (Txt.patchEditor.familyGroup { family: fam, first: show first, last: show (first + familySize - 1) })
    forE first (first + familySize) \i -> D.addOption g (patchLabel bank i) (show i)
  g <- D.addOptGroup sel (Txt.patchEditor.drumGroup { first: show drumFirst, last: show (bankSize - 1) })
  forE drumFirst bankSize \i -> D.addOption g (patchLabel bank i) (show i)
  D.setValue sel <<< show =<< Ref.read env.curPatch

-- | 選んでいる音色の値を画面に反映する (パラメータ・図)
refreshEditor :: Env -> Effect Unit
refreshEditor env = do
  p <- curPatchOf env
  i <- Ref.read env.curPatch
  nameEl <- D.qs "#patchName"
  D.setValue nameEl p.name
  icon <- D.qs "#patchIcon"
  D.setHTML icon (Icons.svg (Icons.keyOfPatch i) 28)
  us <- Ref.read env.updaters
  foreachE us identity
  clip <- Ref.read env.clipboard
  paste <- D.qs "#btnPaste"
  D.setDisabled paste (isNothing clip)
  drawPatchVisuals env

-- | 音色を編集した後の処理。音源にその音色を送り (鳴っている音にも反映)、バンクの保存を予約し、図を描き直す
onPatchEdited :: Env -> Effect Unit
onPatchEdited env = do
  i <- Ref.read env.curPatch
  p <- curPatchOf env
  Au.postPatch i p
  saveBank env
  drawPatchVisuals env

-- | 音色バンクの全部を音源に送る (起動時や、バンクを読み込んだとき)
syncAllPatches :: Env -> Effect Unit
syncAllPatches env = do
  b <- Ref.read env.bank
  Au.postPatches b
  saveBank env

-- | 編集する音色を選ぶ (範囲内に収め、選択欄とエディタを更新する)
selectPatch :: Env -> Int -> Effect Unit
selectPatch env i = do
  let c = clampI 0 (bankSize - 1) i
  Ref.write c env.curPatch
  sel <- D.qs "#patchSelect"
  D.setValue sel (show c)
  refreshEditor env

-- | アルゴリズム図でのオペレータ 4 つの位置 (列, 行)。順番は Presets.algorithms と同じ (つなぎ方はそちらで決まる)
algPositions :: Array (Array (Tuple Number Number))
algPositions =
  [ [ p 0 0, p 1 0, p 2 0, p 3 0 ]
  , [ p 0 0, p 0 1, p 1 0.5, p 2 0.5 ]
  , [ p 1 0, p 0 1, p 1 1, p 2 0.5 ]
  , [ p 0 0, p 1 0, p 1 1, p 2 0.5 ]
  , [ p 0 0, p 1 0, p 0 1, p 1 1 ]
  , [ p 0 1, p 1 0, p 1 1, p 1 2 ]
  , [ p 0 0, p 1 0, p 1 1, p 1 2 ]
  , [ p 0 0, p 0 1, p 0 2, p 0 3 ]
  ]
  where
  p :: forall a. ToNum a => Int -> a -> Tuple Number Number
  p x y = Tuple (toN x) (toNum y)

-- | アルゴリズム番号のキャリア (出力に直接つながるオペレータ)。図でキャリアを区別して描くのに使う
carriersOf :: Int -> Array Int
carriersOf alg = maybe [] _.carriers (A.index algorithms alg)

class ToNum a where
  toNum :: a -> Number

instance ToNum Int where
  toNum = toN

instance ToNum Number where
  toNum = identity

-- | 選んでいる音色の図 (アルゴリズム図と、オペレータごとのエンベロープ図) を描く
drawPatchVisuals :: Env -> Effect Unit
drawPatchVisuals env = do
  p <- curPatchOf env
  svg <- D.qs "#algSvg"
  drawAlg svg p
  let car = carriersOf p.alg
  cols <- D.qsa "#ops .op"
  forWithIndex_ cols \i col -> do
    let isCar = A.elem i car
    D.setClass col "carrier" isCar
    role <- D.qsIn col ".oprole"
    for_ (toMaybe role) \r -> D.setText r (if isCar then Txt.patchEditor.carrier else Txt.patchEditor.modulator)
    cv <- D.qsIn col "canvas.env"
    for_ (toMaybe cv) \c -> for_ (A.index p.ops i) \o -> drawEnv c o isCar

-- | アルゴリズム図の寸法 (SVG の単位): オペレータの箱、箱の並ぶ間隔、図の左と上の余白
algBoxW :: Number
algBoxW = 34.0

algBoxH :: Number
algBoxH = 22.0

algStepX :: Number
algStepX = 58.0

algStepY :: Number
algStepY = 30.0

algPadX :: Number
algPadX = 12.0

algPadY :: Number
algPadY = 20.0

-- | 図の線の引き方: 始点に移る・横に引く・縦に引く (SVG のパスの同じ名前の命令)
data PathCmd = M Number Number | H Number | V Number

-- | SVG の線 (path)。cls は CSS のクラス (色と太さは style.css で決める)、
-- | arrow は終わりに矢じりを付けるか (矢じりの形は drawAlg の marker)
svgPath :: String -> Boolean -> Array PathCmd -> String
svgPath cls arrow cmds =
  "<path d=\"" <> S.joinWith " " (map cmd cmds) <> "\" class=\"" <> cls <> "\"" <> (if arrow then " marker-end=\"url(#arr)\"" else "") <> "/>"
  where
  cmd = case _ of
    M x y -> "M" <> fmtNum x <> "," <> fmtNum y
    H x -> "H" <> fmtNum x
    V y -> "V" <> fmtNum y

-- | SVG の文字。x・y は CSS の text-anchor で決まる基準点と、文字の下端 (ベースライン)
svgText :: String -> Number -> Number -> String -> String
svgText cls x y text = "<text x=\"" <> fmtNum x <> "\" y=\"" <> fmtNum y <> "\" class=\"" <> cls <> "\">" <> text <> "</text>"

-- | アルゴリズム図を SVG で描く。オペレータを箱、変調を矢印、キャリアは色を変え、フィードバック (FB) が 0 でなければ OP1 に自分への矢印と FB の値を添える。
-- |
-- | 箱の並び (列と行) は algPositions、つなぎ方は algorithms の表にあり、ここではそれを px に直して線を引くだけ。
-- | 左から右へ信号が流れ、キャリアの出力は右の縦線 (bus) にまとめて OUT へ出る。
-- | SVG は後に書いたものほど手前に出るので、線 → フィードバック → 箱の順に書き、線の端を箱の下に隠す
drawAlg :: D.Element -> Patch -> Effect Unit
drawAlg svg patch = do
  let
    pos = fromMaybe [] (A.index algPositions patch.alg)
    carriers = carriersOf patch.alg
    maxCol = fromMaybe 0.0 (maximum (map (\(Tuple x _) -> x) pos))
    maxRow = fromMaybe 0.0 (maximum (map (\(Tuple _ y) -> y) pos))
    -- キャリアの出力をまとめる縦線の位置
    busX = algPadX + maxCol * algStepX + algBoxW + 18.0
    -- 箱の左上と、線をつなぐ高さ (箱の中央)
    box i = case A.index pos i of
      Just (Tuple x y) -> { x: algPadX + x * algStepX, y: algPadY + y * algStepY }
      Nothing -> { x: 0.0, y: 0.0 }
    middle i = (box i).y + algBoxH / 2.0
    right i = (box i).x + algBoxW
    -- 変調の矢印 (a が b を変調する)。同じ高さなら横に 1 本、違う高さなら b の少し手前で縦に折れる
    edges = maybe [] _.edges (A.index algorithms patch.alg) <#> \(Tuple a b) ->
      let
        x2 = (box b).x
        turn = if N.abs (middle a - middle b) < 0.5 then [] else [ H (x2 - 9.0), V (middle b) ]
      in
        svgPath "wire" true ([ M (right a) (middle a) ] <> turn <> [ H (x2 - 1.0) ])
    -- 各キャリアから縦線 (bus) までの横線
    outs = carriers <#> \i -> svgPath "wire out" false [ M (right i) (middle i), H busX ]
    yMin = fromMaybe 0.0 (minimum (map middle carriers))
    yMax = fromMaybe 0.0 (maximum (map middle carriers))
    midY = (yMin + yMax) / 2.0
    -- フィードバック: OP1 の箱の上を、右から左へ回って戻る矢印
    op1 = box 0
    feedback =
      if patch.fb > 0 then
        [ svgPath "wire fb" true
            [ M (op1.x + algBoxW - 6.0) op1.y, V (op1.y - 9.0), H (op1.x + 6.0), V (op1.y - 1.0) ]
        , svgText "fblabel" (op1.x + algBoxW + 2.0) (op1.y - 6.0) ("FB" <> show patch.fb)
        ]
      else []
    -- オペレータの箱と番号。ノイズ波形のものは、番号に N を付けて見た目も変える
    boxes = A.range 0 (opCount - 1) <#> \i ->
      let
        b = box i
        noise = maybe false (\o -> o.wave == waveNoise) (A.index patch.ops i)
        cls = (if A.elem i carriers then "obox car" else "obox") <> (if noise then " noise" else "")
      in
        "<rect x=\"" <> fmtNum b.x <> "\" y=\"" <> fmtNum b.y <> "\" width=\"" <> fmtNum algBoxW <> "\" height=\"" <> fmtNum algBoxH
          <> "\" rx=\"4\" class=\"" <> cls <> "\"/>"
          <> svgText "olabel" (b.x + algBoxW / 2.0) (middle i + 4.0) (show (i + 1) <> (if noise then "N" else ""))
    -- 矢じりの形。svgPath の arrow が、この id (arr) を指して使う
    marker =
      "<defs><marker id=\"arr\" viewBox=\"0 0 6 6\" refX=\"5.5\" refY=\"3\" markerWidth=\"6\" markerHeight=\"6\" orient=\"auto\">"
        <> "<path d=\"M0,0 L6,3 L0,6 z\" class=\"arrow\"/></marker></defs>"
    -- キャリアをまとめる縦線と、その中央から出る OUT の矢印
    bus =
      [ svgPath "wire out" false [ M busX yMin, V yMax ]
      , svgPath "wire out" true [ M busX midY, H (busX + 14.0) ]
      , svgText "outlabel" (busX + 17.0) (midY + 4.0) "OUT"
      ]
  D.setAttr svg "viewBox" ("0 0 " <> fmtNum (busX + 46.0) <> " " <> fmtNum (algPadY + maxRow * algStepY + algBoxH + 10.0))
  D.setHTML svg (S.joinWith "" ([ marker ] <> edges <> outs <> bus <> feedback <> boxes))

-- | エンベロープの図の計算: 1 秒を envRate サンプルとして envSamples サンプル (2 秒) ぶん。envKeyOff (1.2 秒) で鍵を離す
envRate :: Number
envRate = 2000.0

envSamples :: Int
envSamples = 4000

envKeyOff :: Int
envKeyOff = 2400

-- | 音源と同じ式 (Synth.Types) で、中央のドを鳴らしたときの減衰量 (dB) の変化を計算する
envCurve :: Op -> { out :: Array Number, onN :: Int }
envCurve o =
  let
    ksb = keyScaleBoost (toN middleC) o.ks
    rate x = if x > 0 then toN x + ksb else 0.0
    arK = attackCoef envRate (rate o.ar)
    drD = dbPerSample envRate (rate o.dr)
    srD = dbPerSample envRate (rate o.sr)
    rrD = dbPerSample envRate (releaseRate o.rr + ksb)
    slDb = sustainDb o.sl
    tlA = totalLevelDb o.tl
    step { env, stage } i =
      let
        now = if i == envKeyOff && stage /= stOff then stRelease else stage
        -- 減衰量を d ずつ増やし、lim に届いたら次の段階へ
        fall d lim next = let e = env + d in if e >= lim then { env: lim, stage: next } else { env: e, stage: now }
      in
        if now == stAttack then
          let e = env - (env + 1.0) * arK in if e <= 0.0 then { env: 0.0, stage: stDecay } else { env: e, stage: now }
        else if now == stDecay then fall drD slDb stSustain
        else if now == stSustain then fall srD envMax stOff
        else if now == stRelease then fall rrD envMax stOff
        else { env, stage: now }
    out = STA.run do
      arr <- STA.new
      st <- STRef.new { env: envMax, stage: stAttack }
      ST.for 0 envSamples \i -> do
        s <- STRef.read st
        let s1 = step s i
        void $ STRef.write s1 st
        void $ STA.push (min envMax (s1.env + tlA)) arr
      pure arr
  in
    { out, onN: envKeyOff }

-- | キャンバスの画素数を表示の大きさと画面の倍率に合わせ、大きさと描画コンテキストを返す
fitCanvas :: D.Element -> Effect { w :: Number, h :: Number, g :: D.Ctx }
fitCanvas cv = do
  dpr <- D.devicePixelRatio
  cw <- D.clientWidth cv
  ch <- D.clientHeight cv
  let
    w = max 1 (truncI (N.round (cw * dpr)))
    h = max 1 (truncI (N.round (ch * dpr)))
  D.setCanvasSize cv w h
  g <- D.getContext cv
  pure { w: toN w, h: toN h, g }

-- | オペレータのエンベロープ (音量の形) の図を描く。横軸は時間で、縦線が鍵を離した時刻、その右がリリース。
-- | 縦軸は減衰量 (envMax = 96 dB で無音)。isCar がキャリアなら緑、モジュレータならオレンジ
drawEnv :: D.Element -> Op -> Boolean -> Effect Unit
drawEnv cv op isCar = do
  { w, h, g } <- fitCanvas cv
  dpr <- D.devicePixelRatio
  D.clearRect g 0.0 0.0 w h
  let
    { out, onN } = envCurve op
    len = toN (A.length out)
    kx = (toN onN / len) * w
  D.setStroke g (cssVar "--env-keyoff")
  D.setLineWidth g 1.0
  D.beginPath g
  D.moveTo g kx 0.0
  D.lineTo g kx h
  D.stroke g
  D.beginPath g
  forE 0 (truncI w) \x -> do
    let
      v = at envMax (Int.floor ((toN x / w) * len)) out
      y = h - 2.0 - (1.0 - v / envMax) * (h - 4.0)
    if x == 0 then D.moveTo g (toN x) y else D.lineTo g (toN x) y
  D.lineTo g w h
  D.lineTo g 0.0 h
  D.closePath g
  D.setFill g (cssVar (if isCar then "--env-carrier-fill" else "--env-mod-fill"))
  D.fill g
  D.setStroke g (cssVar (if isCar then "--env-carrier" else "--env-mod"))
  D.setLineWidth g (1.5 * dpr)
  D.stroke g

-- ================================================================== 音色を選ぶダイアログ
-- 値は呼び出し元の select に書き戻して input と change を送る (select をクリックしたときもこの画面を開く)

-- | 音色を選ぶダイアログを用意する。selector の選択欄 (select) を押すと標準のメニューの代わりにこのダイアログが開き、
-- | 系統のタブと音色の一覧から選べる。選ぶと選択欄の値を変えて change を起こす。Esc・外側のクリック・閉じるボタンで閉じる
initPatchPicker :: String -> Effect Unit
initPatchPicker selector = do
  dlg <- D.qs "#patchDlg"
  fams <- D.qs "#patchFams"
  list <- D.qs "#patchList"
  sel <- D.qs selector
  active <- Ref.new 0 -- 開いている系統のタブの番号
  isOpen <- Ref.new false
  let
    close :: Effect Unit
    close = do
      Ref.write false isOpen
      D.setHidden dlg true

    -- 系統のタブ (選択欄にある系統だけ) と、開いている系統の音色の一覧を作り直す
    render :: Effect Unit
    render = do
      af <- Ref.read active
      cur <- (\v -> fromMaybe (-1) (Int.fromString v)) <$> D.getValue sel
      D.setHTML fams ""
      D.setHTML list ""
      opts <- D.options sel
      vals <- traverse D.getValue opts
      let
        groups = A.nub (map (groupOf <<< fromMaybe (-1) <<< Int.fromString) vals)
      forWithIndex_ allFams \f fam -> when (A.elem f groups) do
        b <- familyTab fam (f == af) (Ref.write f active *> render)
        D.appendChild fams b
      for_ opts \o -> do
        v <- D.getValue o
        let i = fromMaybe (-1) (Int.fromString v)
        when (groupOf i == af && i >= 0) do
          t <- D.textOf o
          b <- patchButton i t (i == cur) do
            D.setValue sel v
            D.dispatch sel "input"
            D.dispatch sel "change"
            close
          D.appendChild list b

    -- いま選んでいる音色の系統を開く (選択欄が使えないとき = リズムパートは何もしない)
    open :: Effect Unit
    open = do
      off <- D.isDisabled sel
      unless off do
        cur <- (\v -> fromMaybe 0 (Int.fromString v)) <$> D.getValue sel
        Ref.write (groupOf cur) active
        Ref.write true isOpen
        render
        D.setHidden dlg false
  -- 標準のドロップダウンは出さずに (preventDefault)、このダイアログを開く
  D.on sel "mousedown" \e -> do
    off <- D.isDisabled sel
    unless off do
      D.preventDefault e
      open
  D.on' "#patchDlgClose" "click" close
  D.on dlg "click" \e -> when (D.isSameEl (D.evTarget e) dlg) close
  D.onWindow "keydown" \e -> do
    o <- Ref.read isOpen
    when (o && D.evKey e == "Escape") close

-- | 音色ダイアログの系統のタブ (on は開いている系統)
familyTab :: String -> Boolean -> Effect Unit -> Effect D.Element
familyTab name on choose = do
  b <- D.createElement "button"
  D.setClassName b ("tab" <> (if on then " on" else ""))
  D.setText b name
  D.on b "click" \_ -> choose
  pure b

-- | 音色ダイアログの一覧のボタン (アイコンと名前)。i は音色番号、cur はいま選んでいる音色
patchButton :: Int -> String -> Boolean -> Effect Unit -> Effect D.Element
patchButton i label cur choose = do
  b <- D.createElement "button"
  D.setClassName b ("song patchbtn" <> (if cur then " cur" else ""))
  ic <- D.createElement "span"
  D.setClassName ic "patch-icon"
  D.setHTML ic (Icons.svg (Icons.keyOfPatch i) 26)
  nm <- D.createElement "span"
  D.setClassName nm "pname"
  D.setText nm label
  D.appendChild b ic
  D.appendChild b nm
  D.on b "click" \_ -> choose
  pure b

-- | 系統の一覧 (GM の系統 + ドラム)
allFams :: Array String
allFams = Txt.names.patchFamilies <> [ Txt.patchEditor.drumFamily ]

-- | 音色番号 → 系統の番号 (ドラムは系統の後ろ)
groupOf :: Int -> Int
groupOf i = if i >= drumFirst then A.length Txt.names.patchFamilies else i / familySize

-- ---------------------------------------------------------------- 音色エディタの操作

-- | 音色エディタを組み立て、音色の選択・名前・コピー・貼り付け・リセット・書き出し・読み込みを結び付ける。
-- | 音色 1 つを変えたら onPatchEdited (音源へ送って保存し、図を描き直す)、
-- | バンク全体を入れ替えたら下の replaced を呼ぶ
setupPatchEditor :: Env -> Effect Unit
setupPatchEditor env = do
  buildEditor env
  refreshPatchSelect env
  refreshEditor env
  patchSel <- D.qs "#patchSelect"
  D.on patchSel "change" \_ -> do
    v <- D.getValue patchSel
    selectPatch env (fromMaybe 0 (Int.fromString v))
  D.on' "#patchPrev" "click" (selectPatch env <<< (_ - 1) =<< Ref.read env.curPatch)
  D.on' "#patchNext" "click" (selectPatch env <<< (_ + 1) =<< Ref.read env.curPatch)
  bindPatchName env
  bindPatchClipboard env
  bindBankButtons env
  D.onWindow "resize" \_ -> drawPatchVisuals env

-- | 音色の名前の欄
bindPatchName :: Env -> Effect Unit
bindPatchName env = do
  patchSel <- D.qs "#patchSelect"
  nameEl <- D.qs "#patchName"
  -- 名前は maxNameLen 文字まで (空なら defaultName)。選択欄の表示もすぐ直す
  D.on nameEl "input" \_ -> do
    v <- D.getValue nameEl
    let nm = SCU.take maxNameLen v
    modifyCur env (_ { name = if nm == "" then defaultName else nm })
    i <- Ref.read env.curPatch
    bank <- Ref.read env.bank
    D.setOptionText patchSel (show i) (patchLabel bank i)
    saveBank env

-- | 音色 1 つの操作: コピー・貼り付け・プリセットに戻す
bindPatchClipboard :: Env -> Effect Unit
bindPatchClipboard env = do
  -- コピー先はアプリの中だけ (OS のクリップボードは使わない)
  D.on' "#btnCopy" "click" do
    p <- curPatchOf env
    Ref.write (Just p) env.clipboard
    flip D.setDisabled false =<< D.qs "#btnPaste"
  let
    afterReplace = do
      onPatchEdited env
      refreshPatchSelect env
      refreshEditor env
  -- 貼り付け先の役割は変えない: MIDI 書き出しの楽器番号 (gm) は貼り付け先のプリセットのもの、
  -- 音程と定位は、ドラムなら今のものを残し、ほかはプリセットのものにする
  D.on' "#btnPaste" "click" do
    clip <- Ref.read env.clipboard
    for_ clip \c -> do
      i <- Ref.read env.curPatch
      p <- curPatchOf env
      let base = preset i
      modifyCur env \_ -> c
        { gm = base.gm
        , note = if isDrum i then p.note else base.note
        , pan = if isDrum i then p.pan else base.pan
        }
      afterReplace
  D.on' "#btnResetPatch" "click" do
    i <- Ref.read env.curPatch
    modifyCur env \_ -> preset i
    afterReplace

-- | バンク全体 (全音色) の操作: 全て初期化・JSON の書き出しと読み込み
bindBankButtons :: Env -> Effect Unit
bindBankButtons env = do
  D.on' "#btnResetAll" "click" do
    ok <- D.confirm Txt.patchEditor.resetAllConfirm
    when ok do
      Ref.write presetBank env.bank
      replaced
  -- バンク全体 (全音色) を JSON で書き出す・読み込む。読み込みは、拡張音色の無い古い形式 (oldBankSize 個) も移し替える
  D.on' "#btnExport" "click" do
    b <- Ref.read env.bank
    D.downloadText "fm-bank.json" (stringifyBank true (jsBank b)) "application/json"
  fileImport <- D.qs "#fileImport"
  D.on fileImport "change" \e -> do
    let files = D.evFiles e
    D.setValue fileImport ""
    for_ (A.head files) \f -> D.readFileBytes f \bytes ->
      case readBank (D.decodeUtf8 bytes) of
        Nothing -> D.alert Txt.patchEditor.importInvalid
        Just arr -> do
          Ref.write (bankFrom (if A.length arr == oldBankSize then migrateOld arr else arr)) env.bank
          replaced
  where
  -- バンク全体を入れ替えた後: 全音色を音源へ送って保存し、選択欄と編集画面を作り直す
  replaced = do
    syncAllPatches env
    refreshPatchSelect env
    refreshEditor env
