// 鍵盤の上を落ちてくるピアノロール (Canvas 2D)
// 音符を「1 秒ごとの箱」に分けて持つ。buckets[i] は、i 秒〜i+1 秒のあいだに鳴っている音符の一覧。
// 描くときは見えている範囲の箱だけを見ればよく、曲が長くても重くならない。
const UNKNOWN_LEN = 0.1; // 消音がまだ分からない音の長さ (秒)
const FRAME_SLACK_MS = 4; // 画面の更新の間隔のゆらぎで、1 回飛ばしてしまわないための余裕
// 強弱を濃さで表す: 音量 v15 がいちばん濃く、SHADE_RANGE_DB 以上小さい音は SHADE_MIN の濃さ
const SHADE_RANGE_DB = 28, SHADE_MIN = 0.22;
const shadeOf = (gain) => SHADE_MIN + (1 - SHADE_MIN) * Math.max(0, Math.min(1, 1 + 20 * Math.log10(gain || 1e-6) / SHADE_RANGE_DB));
const JUMP_SEC = 0.2; // これ以上進んでいたら、間引かずにすぐ描く
const MIDI_NOTES = 128; // ノート番号の数

let buckets = [];
let dur = 0; // 曲の長さ (最後のイベントの時刻)

// events: Mml.Event の配列 (時刻順)。colorOf: トラック名 → 色
export const setRollNotes = (events) => (colorOf) => () => {
  const open = new Map();
  const notes = [];
  const cache = new Map();
  for (const e of events) {
    if (e.drum >= 0) continue;
    if (e.on) {
      const old = open.get(e.v);
      if (old) { old.t1 = e.time; }
      let c = cache.get(e.track);
      if (c === undefined) { c = colorOf(e.track); cache.set(e.track, c); }
      const n = { t0: e.time, t1: e.time + UNKNOWN_LEN, note: e.note, color: c, shade: shadeOf(e.gain) };
      open.set(e.v, n);
      notes.push(n);
    } else {
      const o = open.get(e.v);
      if (o && o.note === e.note) { o.t1 = e.time; open.delete(e.v); }
    }
  }
  dur = events.length ? events[events.length - 1].time : 0;
  buckets = [];
  for (const n of notes) {
    const a = Math.floor(n.t0), b = Math.floor(Math.max(n.t0, n.t1 - 1e-6));
    for (let i = a; i <= b; i++) (buckets[i] || (buckets[i] = [])).push(n);
  }
};

// 描画の状態。キャンバスと設定欄の要素は最初に 1 回だけ探す。
// lastEl 前回描いた再生位置、lastT 前回描いた時刻 (間引き用)、visible 画面に見えているか、
// frameId 重複描画を避ける番号、xs/ws/blk 音ごとの x 位置・幅・黒鍵 (幅が変わったときだけ作り直す)
let cvEl = null, onEl = null, ctx = null;
let visible = true, io = null;
let sizeW = 0, sizeH = 0, ro = null, lastT = 0;
let frameMs = 1000 / 15; // 描き直す間隔 (setRollFps で変える)
let lastEl = -1, lastW = 0, lastH = 0, lastKey = '', frameId = 0, skip = 0;
let xs = null, ws = null, blk = null;

export const setRollFps = (fps) => () => { frameMs = 1000 / fps; };

// ピアノロールを 1 回描く。style は鍵の形 (黒鍵かの判定と、黒鍵の位置・幅の比) と色 (bg・octaveLine)、low〜high は鍵盤の範囲 (ノート番号)。
// el: 再生位置 (秒)、baseWin: 高さが baseHeight のときに表示する秒数 (高くすると、そのぶん先まで見える)、total: 曲の長さ (ループ時は先頭も続けて描く)
// 毎フレーム呼ばれるが、停止中・画面外・非表示・間引き (setRollFps の間隔) のときは何も描かない。
export const drawRollImpl = (style) => (low) => (high) => (el) => (baseWin) => (loop) => (total) => () => {
  if (!cvEl) {
    cvEl = document.getElementById('kbdFall'); onEl = document.getElementById('kbdFallOn');
    // 大きさは変わったときだけ測る (毎フレーム測るとレイアウト計算が走る)
    if (cvEl && window.ResizeObserver) {
      ro = new ResizeObserver(() => { sizeW = cvEl.clientWidth; sizeH = cvEl.clientHeight; lastEl = -1; });
      ro.observe(cvEl);
    }
    // 画面に見えていないとき (スクロールで外れた・別タブ) は描かない
    if (cvEl && window.IntersectionObserver) {
      io = new IntersectionObserver((es) => { visible = es[es.length - 1].isIntersecting; lastEl = -1; });
      io.observe(cvEl);
    }
  }
  const cv = cvEl;
  if (!cv) return;
  const show = !onEl || onEl.checked;
  if (cv.hidden === show) cv.hidden = !show;
  if (!show || !visible || document.hidden) return;
  // 位置が変わっていなければ描き直さない (停止中)。演奏中は指定の fps に間引く
  if (el === lastEl && cv.width === lastW && cv.height === lastH) return;
  const nowT = performance.now();
  if (el > lastEl && el - lastEl < JUMP_SEC && nowT - lastT < frameMs - FRAME_SLACK_MS) return;
  lastT = nowT;
  lastEl = el;
  const cw = sizeW || cv.clientWidth, ch = sizeH || cv.clientHeight;
  if (!cw || !ch) return;
  const win = baseWin * ch / (window.matchMedia('(max-width: 700px)').matches ? 110 : 150);
  // 解像度は 1 倍までにして塗りつぶし量を抑える
  const pw = cw, ph = ch;
  if (cv.width !== pw) cv.width = pw;
  if (cv.height !== ph) cv.height = ph;
  lastW = pw; lastH = ph;
  if (!ctx) ctx = cv.getContext('2d', { alpha: false });
  const g = ctx;
  const key = low + ',' + high + ',' + cw;
  if (key !== lastKey) {
    lastKey = key;
    xs = new Float32Array(MIDI_NOTES); ws = new Float32Array(MIDI_NOTES); blk = new Uint8Array(MIDI_NOTES);
    let whites = 0;
    for (let n = low; n <= high; n++) if (!style.isBlack(n)) whites++;
    const ww = cw / whites;
    let wi = 0;
    for (let n = low; n <= high; n++) {
      if (style.isBlack(n)) { blk[n] = 1; xs[n] = wi * ww - ww * style.blackShift + 0.5; ws[n] = Math.max(1, ww * style.blackWidth - 1); }
      else { xs[n] = wi * ww + 1; ws[n] = Math.max(1, ww - 2); wi++; }
    }
  }
  g.fillStyle = style.bg;
  g.fillRect(0, 0, cw, ch);
  g.fillStyle = style.octaveLine;
  for (let n = low; n <= high; n++) if (n % 12 === 0) g.fillRect(xs[n] - 1, 0, 1, ch);
  const pass = (t) => {
    frameId++;
    const a = Math.floor(Math.max(0, t)), b = Math.floor(t + win);
    const k = ch / win;
    let cur = '';
    for (let i = a; i <= b; i++) {
      const bk = buckets[i];
      if (!bk) continue;
      for (let j = 0; j < bk.length; j++) {
        const n = bk[j];
        if (n.f === frameId) continue;
        const note = n.note;
        if (note < low || note > high || n.t1 < t || n.t0 > t + win) continue;
        n.f = frameId;
        const top = Math.max(0, ch - (n.t1 - t) * k), bot = Math.min(ch, ch - (n.t0 - t) * k);
        if (bot <= top) continue;
        if (n.color !== cur) { cur = n.color; g.fillStyle = cur; }
        g.globalAlpha = n.shade;
        g.fillRect(xs[note], top, ws[note], Math.max(2, bot - top - 1));
      }
    }
  };
  pass(el);
  if (loop && total > 0 && el + win > total) pass(el - total);
  g.globalAlpha = 1;
};
