// 音源ワークレットのテスト: JS の音源・WebAssembly (SIMD なし)・WebAssembly (SIMD) で同じ入力を描いて、出力がビット単位で一致するか確かめる。
//   npm run build && node tools/test_wasm.mjs
// AudioWorkletGlobalScope の代わりに最小の偽物を用意して、本番と同じ output-es/fm-worklet.txt (アプリが読み込むものと同じ) を動かす。
// 内容: 発音・消音を小節の途中にも置き (サンプル単位の区切り)、ノイズ波形のドラム音色、途中で届くメッセージ (Events / SetPatch / Stop / Panic) も含める。
import { readFileSync } from 'node:fs';
import vm from 'node:vm';

const root = new URL('../', import.meta.url).pathname;
const { presetBank } = await import(root + 'output-es/Presets/index.js');
const T = await import(root + 'output-es/Synth.Types/index.js');

// ---- 偽の AudioWorkletGlobalScope
const classes = {};
globalThis.AudioWorkletProcessor = class { constructor() { this.port = { onmessage: null, posted: [], postMessage(m) { this.posted.push(m); } }; } };
globalThis.registerProcessor = (name, cls) => { classes[name] = cls; };
globalThis.sampleRate = 44100;
globalThis.currentFrame = 0;
vm.runInThisContext(readFileSync(root + 'output-es/fm-worklet.txt', 'utf8'));
const Processor = classes['fm-synth'];

const wasmBytes = {
  simd: new Uint8Array(readFileSync(root + 'output-es/engine-simd.wasm')),
  scalar: new Uint8Array(readFileSync(root + 'output-es/engine.wasm')),
};

// ---- 乱数 (毎回同じ並びになるように)
let seed = 12345;
const rand = () => ((seed = (Math.imul(seed, 1103515245) + 12345) >>> 0) / 4294967296);
const ri = (n) => Math.floor(rand() * n);

const N = 128, BLOCKS = 3000;
const mkNotes = (fromFrame, toFrame, count) => {
  const ev = [];
  for (let k = 0; k < count; k++) {
    const v = ri(264), t = fromFrame + ri(toFrame - fromFrame), len = 2000 + ri(60000);
    ev.push({ t, on: true, v, note: 36 + ri(60), gain: 0.2 + rand() * 0.6, pan: ri(128), patch: ri(presetBank.length) });
    ev.push({ t: t + len, on: false, v, note: 0, gain: 0, pan: 64, patch: 0 });
  }
  return ev;
};
const initialEvents = mkNotes(0, 80000, 220);
const laterEvents = mkNotes(1000 * N, 1500 * N, 120);
const changed = { ...presetBank[5], alg: 4, fb: 6 };

const makeProc = (wasm) => {
  const p = new Processor({ processorOptions: { patches: presetBank, events: initialEvents, wasm } });
  return p;
};
const procs = {
  js: makeProc(undefined),
  scalar: makeProc({ scalar: wasmBytes.scalar }),
  simd: makeProc(wasmBytes),
};
const expectKind = { js: 'js', scalar: 'wasm', simd: 'wasm-simd' };
let ok = true;
for (const [k, p] of Object.entries(procs)) {
  const got = p.port.posted[0] && p.port.posted[0].engine;
  console.log(`${k.padEnd(6)} 音源の種類: ${got}`);
  if (got !== expectKind[k]) { ok = false; console.log('  ✗ 期待は', expectKind[k]); }
}

const send = (msg) => { for (const p of Object.values(procs)) p.port.onmessage({ data: msg }); };
const bufs = Object.fromEntries(Object.keys(procs).map((k) => [k, [new Float32Array(N), new Float32Array(N)]]));
let bad = { scalar: 0, simd: 0 }, maxDiff = { scalar: 0, simd: 0 }, nonSilent = 0, peak = 0;

for (let b = 0; b < BLOCKS; b++) {
  if (b === 1000) send(T.Events(laterEvents));
  if (b === 1600) send(T.SetPatch(5)(changed));
  if (b === 2000) send(T.Stop([...Array(60).keys()]));
  if (b === 2500) send(T.Panic);
  if (b === 2600) send(T.Events(mkNotes(2600 * N, 2700 * N, 60)));
  globalThis.currentFrame = b * N;
  for (const [k, p] of Object.entries(procs)) {
    const [L, R] = bufs[k];
    L.fill(0); R.fill(0);
    p.process([], [[L, R]]);
  }
  const [jl, jr] = bufs.js;
  for (const k of ['scalar', 'simd']) {
    const [L, R] = bufs[k];
    let diff = false;
    for (let i = 0; i < N; i++) {
      const d = Math.max(Math.abs(L[i] - jl[i]), Math.abs(R[i] - jr[i]));
      if (d > 0) diff = true;
      maxDiff[k] = Math.max(maxDiff[k], d);
    }
    if (diff) bad[k]++;
  }
  let nz = false;
  for (let i = 0; i < N; i++) { if (jl[i] !== 0) nz = true; peak = Math.max(peak, Math.abs(jl[i])); }
  if (nz) nonSilent++;
}
console.log(`\n${BLOCKS} ブロック (音のあったブロック ${nonSilent}、最大振幅 ${peak.toFixed(3)})`);
for (const k of ['scalar', 'simd']) {
  console.log(`JS との差: ${k.padEnd(6)} 不一致のブロック ${bad[k]}、差の最大 ${maxDiff[k].toExponential(2)}`);
  if (bad[k] > 0) ok = false;
}
if (nonSilent < BLOCKS / 4) { ok = false; console.log('✗ 音が出ているブロックが少なすぎる (テストの入力が不適切)'); }
console.log(ok ? '\nOK: すべて一致' : '\nNG');
process.exit(ok ? 0 : 1);
