// 鍵盤の上を落ちてくるピアノロール (Canvas 2D)
// 音符を「1 秒ごとの箱」に分けて持つ。buckets[i] は、i 秒〜i+1 秒のあいだに鳴っている音符の一覧。
// 描くときは見えている範囲の箱だけを見ればよく、曲が長くても重くならない。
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
      const n = { t0: e.time, t1: e.time + 0.1, note: e.note, color: c, vel: e.gain };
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

// 黒鍵か (C から数えて 1, 3, 6, 8, 10 番目)
const isBlack = (n) => [1, 3, 6, 8, 10].includes(n % 12);

// 描画の状態。キャンバスと設定欄の要素は最初に 1 回だけ探す。
// lastEl 前回描いた再生位置、lastT 前回描いた時刻 (間引き用)、visible 画面に見えているか、
// frameId 重複描画を避ける番号、xs/ws/blk 音ごとの x 位置・幅・黒鍵 (幅が変わったときだけ作り直す)
let cvEl = null, onEl = null, ctx = null;
let visible = true, io = null;
let sizeW = 0, sizeH = 0, ro = null, lastT = 0;
let lastEl = -1, lastW = 0, lastH = 0, lastKey = '', frameId = 0, skip = 0;
let xs = null, ws = null, blk = null;

// ピアノロールを 1 回描く。low〜high は鍵盤の範囲 (ノート番号)。
// el: 再生位置 (秒)、win: 表示する秒数、total: 曲の長さ (ループ時は先頭も続けて描く)
// 毎フレーム呼ばれるが、停止中・画面外・非表示・間引き (約 15 コマ/秒) のときは何も描かない。
export const drawRoll = (low) => (high) => (el) => (win) => (loop) => (total) => () => {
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
  // 位置が変わっていなければ描き直さない (停止中)。演奏中は 30fps に間引く
  if (el === lastEl && cv.width === lastW && cv.height === lastH) return;
  const nowT = performance.now();
  if (el > lastEl && el - lastEl < 0.2 && nowT - lastT < 62) return; // 約 15fps
  lastT = nowT;
  lastEl = el;
  const cw = sizeW || cv.clientWidth, ch = sizeH || cv.clientHeight;
  if (!cw || !ch) return;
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
    xs = new Float32Array(128); ws = new Float32Array(128); blk = new Uint8Array(128);
    let whites = 0;
    for (let n = low; n <= high; n++) if (!isBlack(n)) whites++;
    const ww = cw / whites;
    let wi = 0;
    for (let n = low; n <= high; n++) {
      if (isBlack(n)) { blk[n] = 1; xs[n] = wi * ww - ww * 0.32 + 0.5; ws[n] = Math.max(1, ww * 0.64 - 1); }
      else { xs[n] = wi * ww + 1; ws[n] = Math.max(1, ww - 2); wi++; }
    }
  }
  g.fillStyle = '#151a22';
  g.fillRect(0, 0, cw, ch);
  g.fillStyle = '#232a35';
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
        g.fillRect(xs[note], top, ws[note], Math.max(2, bot - top - 1));
      }
    }
  };
  pass(el);
  if (loop && total > 0 && el + win > total) pass(el - total);
};
