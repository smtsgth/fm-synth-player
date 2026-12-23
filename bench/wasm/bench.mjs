// 音声合成 JS 版 (いまの本番と同じビルド) と WASM 版 (AssemblyScript) の速度比べ。
//   npm run build && npm run bench:wasm [ブロック数]   (output-es/engine-simd.wasm と output-es/ の JS を使う)
// 同じ状態から同じイベントで始め、1 ブロック (128 サンプル) ずつ描いて、かかった時間と出力の差を見る。
import { readFileSync } from 'node:fs';
import { execFileSync } from 'node:child_process';

const here = new URL('.', import.meta.url).pathname;
const root = new URL('../../', import.meta.url).pathname;
execFileSync('npx', ['esbuild', '--bundle', '--format=esm', '--minify-syntax', '--minify-whitespace', '--target=es2020',
  here + 'jsengine.entry.mjs', '--outfile=' + here + 'build/jsengine.mjs'], { cwd: root, stdio: ['ignore', 'ignore', 'inherit'] });
const J = await import(here + 'build/jsengine.mjs');
const wasmBytes = readFileSync(root + 'output-es/engine-simd.wasm');
const mod = await WebAssembly.compile(wasmBytes);

const SR = 44100, N = 128;
const BLOCKS = Number(process.argv[2] || 1500);
const NOFF = 512 * N; // 全ノートオフの時刻 (ブロックの境目に置いて、JS 版と WASM 版で同じ瞬間に切る)

// 持続する音色 (減衰なし): 4 オペレータ全部が鳴り続ける最悪ケース
const op = (mul, tl, wave = 0) => ({ ar: 31, dr: 0, sr: 0, rr: 8, sl: 0, tl, ks: 0, mul, dt: 0, am: false, wave });
const sustained = (alg) => ({ name: 'sus', alg, fb: 5, lfo: { freq: 0, pmd: 0, amd: 0 }, pitch: { start: 0, time: 0.05 },
  ops: [op(1, 20), op(2, 30, 1), op(3, 25, 2), op(1, 0)], gm: -1, note: 60, pan: 64 });
const lfoPatch = { ...sustained(4), lfo: { freq: 5, pmd: 15, amd: 6 }, pitch: { start: 3, time: 0.2 } };

const scenarios = {
  // 実際の音色 (GM の 0〜127 番を順に割り当て)。減衰して消えていくので、後半は軽くなる
  'GM音色 134音': { patches: J.presetBank, voices: 134, patchOf: (v) => v % 128 },
  // 減衰しない 4 オペレータ (最悪ケース。止めないので、最後まで 134 音が鳴りつづける)
  '持続音 134音': { patches: [sustained(4), sustained(0), sustained(7), sustained(5)], voices: 134, patchOf: (v) => v % 4, release: false },
  // LFO とピッチエンベロープ付き (ブロックごとの pow / exp の呼び出しも含む)
  '持続+LFO 134音': { patches: [lfoPatch], voices: 134, patchOf: () => 0, release: false },
};

function makeEvents(sc) {
  const ev = [];
  for (let v = 0; v < sc.voices; v++) {
    ev.push({ t: 0, on: true, v, note: 40 + ((v * 7) % 40), gain: 0.5, pan: (v * 13) % 128, patch: sc.patchOf(v) });
    if (sc.release !== false) ev.push({ t: NOFF, on: false, v, note: 0, gain: 0, pan: 64, patch: 0 });
  }
  return ev;
}

// ---- JS 版: エンジンを作り、t=0 の発音だけ処理して状態を作る
function startJs(sc) {
  const eng = J.create(SR)(J.Nothing)({ patches: sc.patches, events: makeEvents(sc) })();
  J.runDue(eng)(0)();
  return eng;
}

// ---- WASM 版: JS 版と同じ状態の写しをメモリに置く
function startWasm(eng) {
  const inst = new WebAssembly.Instance(mod, { env: { 'Math.pow': Math.pow, 'Math.exp': Math.exp, abort() { throw new Error('abort'); } } });
  const x = inst.exports, mem = x.memory.buffer;
  new Float64Array(mem, x.ST.value, eng.st.length).set(eng.st);
  new Float64Array(mem, x.EXP.value, J.expTab.length).set(J.expTab);
  new Float64Array(mem, x.ROUT.value, J.routing.length).set(J.routing);
  new Float32Array(mem, x.TAB.value, J.tables.length).set(J.tables);
  new Int32Array(mem, x.SEED.value, 1)[0] = eng.seed.value;
  x.init(SR);
  return {
    x,
    L: new Float32Array(mem, x.OUTL.value, N),
    R: new Float32Array(mem, x.OUTR.value, N),
    st: new Float64Array(mem, x.ST.value, eng.st.length),
  };
}

// 全ノートオフ。JS 版は予約したイベントで切り、WASM 版は状態を直接書き換える (Engine.purs の noteOff と同じ: 止まっていないオペレータをリリースへ)
function noteOffAll(w) {
  for (let v = 0; v < 264; v++) for (let k = 0; k < 4; k++) {
    const o = v * 84 + 20 + k * 16 + 3;
    if (w.st[o] !== 0) w.st[o] = 4;
  }
}

const median = (a) => [...a].sort((p, q) => p - q)[a.length >> 1];
const fmt = (ms) => ms.toFixed(1).padStart(7) + ' ms';

function run(sc, name) {
  // 正しさの確認: 同じブロックを JS 版・WASM(スカラ)・WASM(SIMD) で描いて、JS 版との出力の差の最大値を取る
  let eng = startJs(sc);
  let ws = startWasm(eng), wv = startWasm(eng);
  const L = new Float32Array(N), R = new Float32Array(N);
  let dScalar = 0, dSimd = 0, peak = 0;
  const act0 = ws.x.activeVoices();
  for (let b = 0; b < BLOCKS; b++) {
    L.fill(0); R.fill(0);
    if (b === 512 && sc.release !== false) { noteOffAll(ws); noteOffAll(wv); }
    J.process(eng)(L)(R)(b * N)();
    ws.x.processBlock(N);
    wv.x.processBlockSimd(N);
    for (let i = 0; i < N; i++) {
      dScalar = Math.max(dScalar, Math.abs(L[i] - ws.L[i]), Math.abs(R[i] - ws.R[i]));
      dSimd = Math.max(dSimd, Math.abs(L[i] - wv.L[i]), Math.abs(R[i] - wv.R[i]));
      peak = Math.max(peak, Math.abs(L[i]));
    }
  }
  const actEnd = wv.x.activeVoices();

  // 速度: 同じ作業を何回か繰り返して中央値を取る
  const timeJs = [], timeScalar = [], timeSimd = [];
  const timed = (list, fn, mk) => {
    const w = mk();
    const t0 = performance.now();
    for (let b = 0; b < BLOCKS; b++) fn(w, b);
    list.push(performance.now() - t0);
  };
  for (let rep = 0; rep < 7; rep++) {
    eng = startJs(sc);
    const t0 = performance.now();
    for (let b = 0; b < BLOCKS; b++) { L.fill(0); R.fill(0); J.process(eng)(L)(R)(b * N)(); }
    timeJs.push(performance.now() - t0);
    timed(timeScalar, (w, b) => { if (b === 512 && sc.release !== false) noteOffAll(w); w.x.processBlock(N); }, () => startWasm(startJs(sc)));
    timed(timeSimd, (w, b) => { if (b === 512 && sc.release !== false) noteOffAll(w); w.x.processBlockSimd(N); }, () => startWasm(startJs(sc)));
  }
  const mj = median(timeJs), ms = median(timeScalar), mv = median(timeSimd);
  const budget = (BLOCKS * N / SR) * 1000; // 実時間 (ms)
  const pct = (ms_) => (ms_ / budget * 100).toFixed(1).padStart(5) + '%';
  console.log(`\n■ ${name}  (${BLOCKS} ブロック = ${(budget / 1000).toFixed(1)} 秒分、鳴っているボイス ${act0} → ${actEnd}、最大振幅 ${peak.toFixed(3)})`);
  console.log(`  JS            ${fmt(mj)}   実時間の ${pct(mj)}`);
  console.log(`  WASM スカラ   ${fmt(ms)}   実時間の ${pct(ms)}   JS の ${(mj / ms).toFixed(2)} 倍   出力の差の最大 ${dScalar.toExponential(2)}`);
  console.log(`  WASM SIMD     ${fmt(mv)}   実時間の ${pct(mv)}   JS の ${(mj / mv).toFixed(2)} 倍 (スカラの ${(ms / mv).toFixed(2)} 倍)   出力の差の最大 ${dSimd.toExponential(2)}`);
}

console.log(`Node ${process.version}  サンプルレート ${SR}  ブロック ${N}  1 ブロックの持ち時間 ${(N / SR * 1000).toFixed(2)} ms`);
for (const [name, sc] of Object.entries(scenarios)) run(sc, name);
