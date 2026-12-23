// WebAssembly の音源を呼ぶ薄い接続 (Synth/Worklet.js が作った w を受け取る。w の中身はそちらを参照)
export const stateOf = (w) => w.st;
export const capacity = (w) => w.cap;
// 表をメモリへ写す。ノイズの乱数の種は JS 版 (Engine.purs の seed) と同じ値にする (WAV の結果が JS 版と一致するように)
export const setup = (w, expTab, routing, tables, sr) => {
  const x = w.x, buf = x.memory.buffer;
  new Float64Array(buf, x.EXP.value, expTab.length).set(expTab);
  new Float64Array(buf, x.ROUT.value, routing.length).set(routing);
  new Float32Array(buf, x.TAB.value, tables.length).set(tables);
  new Int32Array(buf, x.SEED.value, 1)[0] = 0x2545f491;
  x.init(sr);
};
export const begin = (w, n) => { w.x.clearOut(n); };
export const render = (w, s, e) => { w.render(s, e); };
// 出力へ足す (Float32Array への書き込みで単精度に丸められる。0 に足すので、値はそのまま写る)
export const finish = (w, outL, outR, n) => {
  const l = w.L, r = w.R;
  for (let i = 0; i < n; i++) { outL[i] += l[i]; outR[i] += r[i]; }
};
