-- | 楽譜エディタの編集操作: 入力・削除・移動・コピー・元に戻す、MML への書き出し
module Score.Editor.Edit where

import Prelude

import Data.Array as A
import Data.Foldable (foldl, for_, maximum, minimum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set as Set
import Effect (Effect)
import Effect.Ref as Ref
import Score.Editor.Base (Env, Snap, curKeyOf, curLen, curPart, extendEnd, modifyPart, selected)
import Score.Editor.Draw (render, updateSize)
import Score.Editor.Status (refreshInspector, refreshParts, refreshToolbar, updateStatus)
import Score.Model as SM
import Score.Model (Part, SNote)
import Util (clampI)
import Web.Dom as D

-- | 元に戻す・やり直し用に、いまの楽譜・選択パート・カーソルを記録する
snapshot :: Env -> Effect Snap
snapshot env = do
  st <- Ref.read env.st
  pure { score: st.score, cur: st.cur, cursor: st.cursor }

-- | 編集の前に呼ぶ。いまの状態を「元に戻す」の履歴 (最大 200 件) に積み、「やり直し」の履歴を空にする
pushUndo :: Env -> Effect Unit
pushUndo env = do
  s <- snapshot env
  Ref.modify_ (\u -> let u2 = A.snoc u s in if A.length u2 > 200 then A.drop 1 u2 else u2) env.undoStack
  Ref.write [] env.redoStack

-- | 記録した状態に戻す (選択は解除し、音符の id の連番も合わせる)
restore :: Env -> Snap -> Effect Unit
restore env s = do
  Ref.modify_ (\st -> st { score = s.score, cur = clampI 0 (A.length s.score.parts - 1) s.cur, cursor = s.cursor, sel = Set.empty }) env.st
  Ref.modify_ (max (SM.maxId s.score + 1)) env.nextId

-- | 元に戻す。いまの状態を「やり直し」に積んでから、履歴の最後の状態に戻す
undo :: Env -> Effect Unit
undo env = do
  u <- Ref.read env.undoStack
  for_ (A.last u) \s -> do
    cur <- snapshot env
    Ref.modify_ (_ `A.snoc` cur) env.redoStack
    Ref.write (fromMaybe [] (A.init u)) env.undoStack
    restore env s
    changed env false

-- | やり直す (undo の逆)
redo :: Env -> Effect Unit
redo env = do
  r <- Ref.read env.redoStack
  for_ (A.last r) \s -> do
    cur <- snapshot env
    Ref.modify_ (_ `A.snoc` cur) env.undoStack
    Ref.write (fromMaybe [] (A.init r)) env.redoStack
    restore env s
    changed env false

-- | 編集後: 並べ直し・描画・MML への書き戻し
changed :: Env -> Boolean -> Effect Unit
changed env noExport = do
  Ref.modify_ (\st -> st { score = st.score { parts = map SM.sortNotes st.score.parts } }) env.st
  refreshParts env
  refreshInspector env
  updateStatus env
  updateSize env
  render env
  D.clearTimeout =<< Ref.read env.exportTimer
  Ref.write 0 env.exportTimer
  unless noExport do
    t <- D.setTimeout 250 (flushExport env)
    Ref.write t env.exportTimer

-- | 楽譜を MML に書き出して、MML の入力欄に反映する (待っている書き出しがあれば取り消してすぐ行う)
flushExport :: Env -> Effect Unit
flushExport env = do
  D.clearTimeout =<< Ref.read env.exportTimer
  Ref.write 0 env.exportTimer
  st <- Ref.read env.st
  let text = SM.exportMML st.score ""
  Ref.write text env.lastExported
  env.api.setMML text

-- | 新しい音符の id を振る
newId :: Env -> Effect Int
newId env = Ref.modify (_ + 1) env.nextId

-- | 音符を置く。join: 同じ時刻の音に重ねて和音にする (長さは既にある和音に合わせる)
insertNote :: Env -> Number -> Int -> { join :: Boolean, noUndo :: Boolean, keepCursor :: Boolean } -> Effect Unit
insertNote env tick value opts = do
  st0 <- Ref.read env.st
  id <- newId env
  let
    p = curPart st0
    len = case A.find (\m -> m.tick == tick) p.notes of
      Just mate | not p.rhythm && opts.join -> mate.len
      _ -> curLen st0
    n = (if p.rhythm then SM.mkNote tick len (-1) value else SM.mkNote tick len (clampI SM.noteMin SM.noteMax value) (-1)) { id = id }
  unless opts.noUndo $ pushUndo env
  let
    p2 = SM.resolveOverlaps (Set.singleton id) opts.join (p { notes = A.snoc p.notes n })
    placed = A.find (\m -> m.id == id) p2.notes
    sel = case placed of
      Just _ -> Set.singleton id
      Nothing -> -- 同じ音が既にあった
        case A.find (\m -> m.tick == tick && (if p.rhythm then m.drum == value else m.note == n.note)) p2.notes of
          Just same -> Set.singleton same.id
          Nothing -> Set.empty
    st1 = (modifyPart (const p2) st0) { sel = sel }
    st2 = if opts.keepCursor then st1 else st1 { cursor = tick + len }
  Ref.write (extendEnd st2) env.st
  preview env p2 (fromMaybe n placed)

-- | 音符を置いた・選んだときの試聴。ドラムは 0.2 秒、それ以外は 0.28 秒鳴らす (音符の音色・定位があればそれ、なければパートの設定)
preview :: Env -> Part -> SNote -> Effect Unit
preview env p n =
  if p.rhythm then env.api.previewDrum n.drum 200
  else env.api.previewNote (if n.patch >= 0 then n.patch else p.patch) n.note 280 (if n.pan >= 0 then n.pan else p.pan)

-- | 選択中の音符を消す。消したら true (元に戻せる)、選択がなければ何もせず false
deleteSelection :: Env -> Effect Boolean
deleteSelection env = do
  st <- Ref.read env.st
  if Set.isEmpty st.sel then pure false
  else do
    pushUndo env
    Ref.write ((modifyPart (\p -> p { notes = A.filter (\n -> not (Set.member n.id st.sel)) p.notes }) st) { sel = Set.empty }) env.st
    changed env false
    pure true

-- | 選択中の音符を半音 semi だけ移調する (範囲外には出さない。リズムパートでは何もしない)
transposeSel :: Env -> Int -> Effect Unit
transposeSel env semi = do
  st <- Ref.read env.st
  let p = curPart st
  unless (Set.isEmpty st.sel || p.rhythm) do
    pushUndo env
    let
      p2 = p { notes = map (\n -> if Set.member n.id st.sel then n { note = clampI SM.noteMin SM.noteMax (n.note + semi) } else n) p.notes }
    Ref.write (modifyPart (const p2) st) env.st
    for_ (A.find (\n -> Set.member n.id st.sel) p2.notes) (preview env p2)
    changed env false

-- | 移調。scope: "sel" 選択した音 / "part" 現在のパート / "all" 曲全体 (調号も移す)。
-- | 音域 (C0〜B8) を超える音があるときは何も変えず、その旨のメッセージを返す。成功したら ""。
transposeScope :: Env -> String -> Int -> Effect String
transposeScope env scope semi = do
  st <- Ref.read env.st
  let
    inScope :: Int -> Part -> SNote -> Boolean
    inScope i p n = case scope of
      "sel" -> i == st.cur && Set.member n.id st.sel
      "part" -> i == st.cur
      _ -> not p.rhythm
    parts = A.mapWithIndex (\i p -> if p.rhythm then p else p { notes = map (\n -> if inScope i p n then n { note = n.note + semi } else n) p.notes }) st.score.parts
    hit = A.length (A.filter (\n -> n.note < SM.noteMin || n.note > SM.noteMax) (A.concatMap (\p -> if p.rhythm then [] else p.notes) (A.mapWithIndex (\i p -> p { notes = A.filter (inScope i p) p.notes }) parts)))
    anyNote = A.any (\p -> not p.rhythm && not (A.null p.notes)) st.score.parts
    cur = A.index st.score.parts st.cur
    rhythmCur = maybe false _.rhythm cur
  if semi == 0 then pure "移調する半音数が 0 です"
  else if scope == "sel" && Set.isEmpty st.sel then pure "移調する音を選択してください"
  else if scope /= "all" && rhythmCur then pure "ドラムのパートは移調できません"
  else if not anyNote then pure "移調する音がありません"
  else if hit > 0 then pure ("音域 (C0〜B8) を超える音が " <> show hit <> " 個あるため、移調しませんでした")
  else do
    pushUndo env
    let
      k = curKeyOf st.score
      -- 調号 (♯ の数): 半音 1 つで 5 度 (♯ 7 つ分) 動く。-5〜6 に収める
      k2 = ((k + 7 * semi + 5) `mod` 12 + 12) `mod` 12 - 5
      score2 = if scope == "all" then st.score { parts = parts, key = Just k2 } else st.score { parts = parts }
    Ref.write st { score = score2 } env.st
    changed env false
    pure ""

-- | 選択中の音符を時間方向に dt0 ティックずらす (0 より前には出さない。重なった音は切り詰めるか消す)
shiftSel :: Env -> Number -> Effect Unit
shiftSel env dt0 = do
  st <- Ref.read env.st
  let
    sel = selected st
    minTick = fromMaybe 0.0 (minimum (map _.tick sel))
    dt = if minTick + dt0 < 0.0 then -minTick else dt0
  unless (A.null sel || dt == 0.0) do
    pushUndo env
    let
      st2 = modifyPart (\p -> SM.resolveOverlaps st.sel true (p { notes = map (\n -> if Set.member n.id st.sel then n { tick = n.tick + dt } else n) p.notes })) st
    Ref.write st2 { cursor = max 0.0 (st.cursor + dt) } env.st
    changed env false

-- | 選択中の音符の長さを、いま選んでいる入力の音長にそろえる。最後の音符の終わりにカーソルを移す
setLenOfSel :: Env -> Effect Unit
setLenOfSel env = do
  st <- Ref.read env.st
  unless (Set.isEmpty st.sel) do
    pushUndo env
    let
      len = curLen st
      st2 = modifyPart (\p -> SM.resolveOverlaps st.sel true (p { notes = map (\n -> if Set.member n.id st.sel then n { len = len } else n) p.notes })) st
      sel2 = selected st2
      last = foldl (\a b -> case a of
        Nothing -> Just b
        Just x -> if b.tick > x.tick then Just b else a) Nothing sel2
    Ref.write (case last of
      Just l -> st2 { cursor = l.tick + l.len }
      Nothing -> st2) env.st
    changed env false

-- | 選択中の音符をクリップボードにコピーする (cut なら切り取り)。先頭の音符を 0 とした相対位置で持つ
copySel :: Env -> Boolean -> Effect Unit
copySel env cut = do
  st <- Ref.read env.st
  let list = A.sortWith _.tick (selected st)
  for_ (A.head list) \first -> do
    let
      t0 = first.tick
      span = fromMaybe 0.0 (maximum (map (\n -> n.tick + n.len) list)) - t0
    Ref.write (Just { rhythm: (curPart st).rhythm, notes: map (\n -> n { tick = n.tick - t0 }) list, span }) env.clip
    when cut $ void (deleteSelection env)

-- | クリップボードの音符をカーソル位置に貼り付ける。リズムとメロディが違うパートには貼れない。
-- | メロディのときは貼る範囲を先に空け (SM.clearRange)、重なった音を調整し、貼った音符を選択して、カーソルを貼った範囲の後ろに移す
paste :: Env -> Effect Unit
paste env = do
  st <- Ref.read env.st
  mc <- Ref.read env.clip
  let p = curPart st
  case mc of
    Just clip | clip.rhythm == p.rhythm -> do
      pushUndo env
      added <- A.foldM (\acc n -> do
        id <- newId env
        pure (A.snoc acc (n { tick = n.tick + st.cursor, id = id }))) [] clip.notes
      let
        ids = Set.fromFoldable (map _.id added)
        p1 = if p.rhythm then p else SM.clearRange st.cursor (st.cursor + clip.span) p
        p2 = SM.resolveOverlaps ids true (p1 { notes = p1.notes <> added })
        st2 = (modifyPart (const p2) st) { sel = ids, cursor = st.cursor + clip.span }
      Ref.write (extendEnd st2) env.st
      changed env false
    _ -> pure unit

-- | 入力の基本の音長 (付点・3 連符を除く) を変える
setBaseLen :: Env -> Number -> Effect Unit
setBaseLen env l = do
  Ref.modify_ (_ { baseLen = l }) env.st
  afterLenChange env

-- | 音長を変えたあとの処理。全音符に付点は付けられないので外す。ツールバーを更新し、選択中の音符があればその長さも変える
afterLenChange :: Env -> Effect Unit
afterLenChange env = do
  Ref.modify_ (\st -> if st.baseLen == 192.0 && st.dotted then st { dotted = false } else st) env.st
  refreshToolbar env
  st <- Ref.read env.st
  if not (Set.isEmpty st.sel) then setLenOfSel env else render env
