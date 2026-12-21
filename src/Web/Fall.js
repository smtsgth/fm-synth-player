// 鍵盤の上を落ちてくるピアノロール (Canvas 2D)
let buckets = [];
let dur = 0;

// events: Mml.Event の配列 (時刻順)。colorOf: トラック名 → 色
export const setNotes = (events) => (colorOf) => () => {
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

const isBlack = (n) => [1, 3, 6, 8, 10].includes(n % 12);

// el: 再生位置 (秒)、win: 表示する秒数、total: 曲の長さ (ループ時は先頭も続けて描く)
export const draw = (low) => (high) => (el) => (win) => (loop) => (total) => () => {
  const cv = document.getElementById('kbdFall');
  const on = document.getElementById('kbdFallOn');
  if (!cv) return;
  const show = !on || on.checked;
  if (cv.hidden === show) cv.hidden = !show;
  if (!show) return;
  const cw = cv.clientWidth, ch = cv.clientHeight;
  if (!cw || !ch) return;
  const dpr = window.devicePixelRatio || 1;
  const pw = Math.round(cw * dpr), ph = Math.round(ch * dpr);
  if (cv.width !== pw) cv.width = pw;
  if (cv.height !== ph) cv.height = ph;
  const g = cv.getContext('2d');
  g.setTransform(dpr, 0, 0, dpr, 0, 0);
  g.clearRect(0, 0, cw, ch);
  let whites = 0;
  for (let n = low; n <= high; n++) if (!isBlack(n)) whites++;
  const ww = cw / whites;
  // 各音の x 位置 (鍵盤と同じ並び)
  const pos = (n) => {
    let wi = 0;
    for (let k = low; k < n; k++) if (!isBlack(k)) wi++;
    return isBlack(n) ? [wi * ww - ww * 0.32, ww * 0.64] : [wi * ww, ww];
  };
  // 縦の目盛り (オクターブ区切りの薄い線)
  g.fillStyle = 'rgba(128,140,160,0.14)';
  for (let n = low; n <= high; n++) if (n % 12 === 0) g.fillRect(pos(n)[0], 0, 1, ch);
  const pass = (t) => {
    const seen = new Set();
    const a = Math.floor(Math.max(0, t)), b = Math.floor(t + win);
    for (let i = a; i <= b; i++) {
      const bk = buckets[i];
      if (!bk) continue;
      for (const n of bk) {
        if (n.note < low || n.note > high) continue;
        if (n.t1 < t || n.t0 > t + win) continue;
        if (seen.has(n)) continue;
        seen.add(n);
        const [x, w] = pos(n.note);
        const yb = ch * (1 - (n.t0 - t) / win);
        const yt = ch * (1 - (n.t1 - t) / win);
        const top = Math.max(0, yt), bot = Math.min(ch, yb);
        if (bot <= top) continue;
        g.globalAlpha = 0.45 + 0.5 * Math.min(1, n.vel || 0.7);
        g.fillStyle = n.color;
        const m = isBlack(n.note) ? 0.5 : 1;
        g.fillRect(x + m, top, Math.max(1, w - 2 * m), Math.max(2, bot - top - 1));
      }
    }
    g.globalAlpha = 1;
  };
  pass(el);
  if (loop && total > 0 && el + win > total) pass(el - total);
};
