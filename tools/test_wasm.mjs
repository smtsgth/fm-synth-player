// =====================================================================================================================
// 音源ワークレットのテスト: JS の音源・WebAssembly (SIMD なし)・WebAssembly (SIMD) の 3 つに同じ入力を与えて、
// 出力がビット単位で一致するか確かめる。
// =====================================================================================================================
//   npm run build && npm run test:wasm      (= node tools/test_wasm.mjs。一致すれば 0、ずれたら 1 で終わる)
//
// 【なぜ必要か】
//   WebAssembly の音源 (wasm/gen.mjs が生成) は、src/Synth/Engine.purs の render を写したもので、2 か所に同じ計算がある。
//   どちらかだけを直すと音が変わってしまうので、出力が一致しつづけることを、このテストで確かめる。
//   一致は「ほとんど同じ」ではなく「完全に同じ (差が 0)」を要求する。音の差を許す余地を作ると、変え忘れの小さなずれを見逃すため。
//
// 【どう動かすか】
//   ブラウザの AudioWorkletGlobalScope の代わりに、必要な名前だけを持つ偽物を globalThis に用意し (AudioWorkletProcessor・
//   registerProcessor・sampleRate・currentFrame)、アプリが読み込むものと同じ output-es/fm-worklet.txt を実行する。
//   登録されたクラス (Processor) を、3 通りの設定で作って、同じ入力を与える:
//     js      … processorOptions に wasm を渡さない (JS の音源)
//     scalar  … SIMD なし版だけを渡す
//     simd    … SIMD 版と SIMD なし版を渡す (SIMD 版が使われる)
//   そのうえで、ブロックごとに process を呼んで、出力 (左右のバッファ) を JS と比べる。
//
// 【確かめる内容】
//   1. メモリ配置: Engine.purs が作る表 (expTab・routing・tables) の長さが、WebAssembly 側の領域とぴったり合っているか
//   2. 音源の種類: それぞれの設定で、期待した音源 (js / wasm / wasm-simd) が使われているか (ワークレットが port で知らせる値)
//   3. 大きなブロック: 上限 (wasmBlockSize サンプル) ちょうど (WebAssembly で計算) と、超えるとき (JS で計算) の出力
//   4. 3000 ブロックの連続した出力。発音・消音を、ブロックの途中 (サンプル単位) にも置き、ノイズ波形のドラム音色を含め、
//      途中で届くメッセージ (Events / SetPatch / Stop / Panic) も与える
import { readFileSync } from 'node:fs';
import vm from 'node:vm';

const root = new URL('../', import.meta.url).pathname;
// output-es/ は npm run build が作る PureScript のコンパイル結果 (JS)。音色のバンク、メッセージの型 (データ構成子)、
// 大きさの定数 (ボイス数・1 ボイスの状態の数・出力の上限) を借りる
const { presetBank } = await import(root + 'output-es/Presets/index.js');
const T = await import(root + 'output-es/Synth.Types/index.js');
const E = await import(root + 'output-es/Synth.Engine/index.js');

// ---- 偽の AudioWorkletGlobalScope
// AudioWorkletProcessor は port (メインスレッドとのやりとり) だけ持てばよい。port.posted に、ワークレットが送ったメッセージを溜める。
// registerProcessor は、登録されたクラスを classes に取っておく。vm.runInThisContext は、fm-worklet.txt (esbuild が 1 つにまとめた IIFE) を、
// このファイルのグローバルの中で実行する (中で FMWorklet.main() が呼ばれ、defineProcessor が registerProcessor を呼ぶ)
const classes = {};
globalThis.AudioWorkletProcessor = class { constructor() { this.port = { onmessage: null, posted: [], postMessage(m) { this.posted.push(m); } }; } };
globalThis.registerProcessor = (name, cls) => { classes[name] = cls; };
globalThis.sampleRate = 44100;
globalThis.currentFrame = 0;
vm.runInThisContext(readFileSync(root + 'output-es/fm-worklet.txt', 'utf8'));
const Processor = classes[T.processorName];

// ---- 1. メモリ配置の確認: Engine.purs が作る表の長さが、WebAssembly 側に取ってある領域とぴったり合っているか。
// 領域が足りないと、表の最後が次の領域に重なる。重なった部分が使われない限り音には出ないので、出力の一致だけでは見つからない。ここで確かめる。
// WebAssembly の exports の ST・EXP・ROUT・TAB・OUTL・OUTR・SEED は、メモリの中の位置 (バイト)。隣り合う位置の差が、その領域の大きさになる
// (wasm/gen.mjs のメモリ配置を参照)。波形表のあとの OUTL は 16 バイト境界に切り上げてあるので、そのぶんを見込む。
// 各表の長さは JS 側で数える。WebAssembly のモジュールを、ここでも (ワークレットとは別に) 1 つ作って exports を読む
let layoutOk = true;
for (const file of ['engine-simd.wasm', 'engine.wasm']) {
  const x = new WebAssembly.Instance(new WebAssembly.Module(readFileSync(root + 'output-es/' + file)),
    { env: { 'Math.pow': Math.pow, 'Math.exp': Math.exp, abort() { throw new Error('abort'); } } }).exports;
  const g = (n) => x[n].value;
  // [名前, 実際の領域の大きさ, 必要な大きさ]
  const checks = [
    ['減衰の表 (expTab)', g('ROUT') - g('EXP'), E.expTab.length * 8],
    ['アルゴリズムの表 (routing)', g('TAB') - g('ROUT'), E.routing.length * 8],
    ['波形表 (tables)', g('OUTL') - g('TAB'), (E.tables.length * 4 + 15) & ~15], // OUTL は 16 バイト境界に切り上げてある
    ['全ボイスの状態 (st)', g('EXP') - g('ST'), T.numVoices * E.voiceStride * 8],
  ];
  for (const [name, got, want] of checks) {
    if (got !== want) { layoutOk = false; console.log(`✗ ${file}: ${name} の領域が ${got} バイト (必要 ${want} バイト)`); }
  }
  if (g('OUTR') - g('OUTL') !== T.wasmBlockSize * 4) { layoutOk = false; console.log(`✗ ${file}: 出力バッファが ${T.wasmBlockSize} サンプルではない`); }
  if (g('SEED') + 4 > x.memory.buffer.byteLength) { layoutOk = false; console.log(`✗ ${file}: メモリが足りない`); }
}
console.log(layoutOk ? 'メモリ配置: 表の長さと領域がすべて一致' : 'メモリ配置: 不一致あり');

// アプリがワークレットへ渡すのと同じ形 ({ simd, scalar } のバイト列。Audio.js の newWorkletNode)
const wasmBytes = {
  simd: new Uint8Array(readFileSync(root + 'output-es/engine-simd.wasm')),
  scalar: new Uint8Array(readFileSync(root + 'output-es/engine.wasm')),
};

// ---- 入力 (毎回同じになるように、乱数は自前の線形合同法にして、種を固定する)
// rand() は [0, 1) の乱数、ri(n) は 0〜n-1 の整数
let seed = 12345;
const rand = () => ((seed = (Math.imul(seed, 1103515245) + 12345) >>> 0) / 4294967296);
const ri = (n) => Math.floor(rand() * n);

// N は 1 ブロックのサンプル数 (Web Audio の標準は 128)、BLOCKS は連続して描くブロックの数 (約 8.7 秒)
const N = 128, BLOCKS = 3000;
// 発音・消音の予約を count 組作る。t はサンプルフレーム (ブロックの境目とは限らない = 途中で区切られる)。
//   ボイスは 0〜263 (メロディ・リズム・鍵盤のすべての範囲) から、音色は presetBank 全体 (GM・拡張・ドラム。ノイズ波形のものを含む) から
//   ランダムに選び、約 0.05〜1.4 秒鳴らして消す。同じボイスが重なって選ばれることもある (再発音・割り込みも試される)
const mkNotes = (fromFrame, toFrame, count) => {
  const ev = [];
  for (let k = 0; k < count; k++) {
    const v = ri(T.numVoices), t = fromFrame + ri(toFrame - fromFrame), len = 2000 + ri(60000);
    ev.push({ t, on: true, v, note: 36 + ri(60), gain: 0.2 + rand() * 0.6, pan: ri(128), patch: ri(presetBank.length), modDepth: k % 3 === 0 ? k % 128 : 0 });
    ev.push({ t: t + len, on: false, v, note: 0, gain: 0, pan: 64, patch: 0, modDepth: 0 });
  }
  return ev;
};
// 作成時に渡す予約 (最初の約 1.8 秒に 220 音)、ブロック 1000 のときにメッセージで追加する予約 (120 音)、
// ブロック 1600 で、音色 5 番を差し替える内容 (アルゴリズムとフィードバックを変える)
const initialEvents = mkNotes(0, 80000, 220);
const laterEvents = mkNotes(1000 * N, 1500 * N, 120);
const changed = { ...presetBank[5], alg: 4, fb: 6 };

// 3 通りの設定で、ワークレットのプロセッサを作る。wasm が undefined なら JS の音源 (Worklet.js の loadWasm が null を返す)
const makeProc = (wasm) => {
  const p = new Processor({ processorOptions: { patches: presetBank, events: initialEvents, wasm } });
  return p;
};
const procs = {
  js: makeProc(undefined),
  scalar: makeProc({ scalar: wasmBytes.scalar }),
  simd: makeProc(wasmBytes),
};

// ---- 2. 音源の種類: ワークレットが作った直後に port で知らせる { engine: 種類 } が、期待どおりか
const expectKind = { js: 'js', scalar: 'wasm', simd: 'wasm-simd' };
let ok = layoutOk;
for (const [k, p] of Object.entries(procs)) {
  const got = p.port.posted[0] && p.port.posted[0].engine;
  console.log(`${k.padEnd(6)} 音源の種類: ${got}`);
  if (got !== expectKind[k]) { ok = false; console.log('  ✗ 期待は', expectKind[k]); }
}

// ---- 4. 連続した出力の比較 (大きなブロックのテスト (3) は、この後の「大きなブロック」の節にある)
// send は、3 つのプロセッサに同じメッセージを送る。メッセージは PureScript のデータ構成子 (Synth.Types) で作る。
// bufs は、プロセッサごとの出力バッファ (左右)。bad は不一致のブロック数、maxDiff は差の最大、
// nonSilent は JS の出力に音があったブロック数、peak は JS の出力の最大振幅 (テストの入力が無音でないことの確認に使う)
const send = (msg) => { for (const p of Object.values(procs)) p.port.onmessage({ data: msg }); };
const bufs = Object.fromEntries(Object.keys(procs).map((k) => [k, [new Float32Array(N), new Float32Array(N)]]));
let bad = { scalar: 0, simd: 0 }, maxDiff = { scalar: 0, simd: 0 }, nonSilent = 0, peak = 0;

for (let b = 0; b < BLOCKS; b++) {
  // 途中で届くメッセージ。ブロックの始めに処理される (ブロックの途中では処理されない)
  if (b === 1000) send(T.Events(laterEvents)); // 予約の追加
  if (b === 1600) send(T.SetPatch(5)(changed)); // 音色 5 番の更新 (鳴っているボイスにも反映される)
  if (b === 2000) send(T.Stop([...Array(60).keys()])); // ボイス 0〜59 の予約を捨てて、鳴っていればリリースへ
  if (b === 2500) send(T.Panic); // 全部即停止
  if (b === 2600) send(T.Events(mkNotes(2600 * N, 2700 * N, 60))); // 停止のあとの再開
  // Web Audio が process を呼ぶときの currentFrame (ブロックの先頭のサンプルフレーム) を、同じように更新する
  globalThis.currentFrame = b * N;
  for (const [k, p] of Object.entries(procs)) {
    // 出力バッファは 0 にして渡す (ブラウザも 0 で渡す。process は「足す」ので、その約束に合わせる)。
    // process(入力, 出力): 出力は [チャンネルの配列] の配列で、ここではステレオ 1 出力。入力は使わない
    const [L, R] = bufs[k];
    L.fill(0); R.fill(0);
    p.process([], [[L, R]]);
  }
  // JS の出力 (jl, jr) との差。1 サンプルでも違えば、そのブロックは不一致 (差が 0 より大きいか、で見る)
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
  // 入力が実際に音を出しているかの確認用 (全部無音なら、一致しても意味がない)
  let nz = false;
  for (let i = 0; i < N; i++) { if (jl[i] !== 0) nz = true; peak = Math.max(peak, Math.abs(jl[i])); }
  if (nz) nonSilent++;
}

// ---- 3. 大きなブロック: 1 ブロックに描ける上限 (wasmBlockSize) ちょうどは WebAssembly で、超えると JS で計算する
// (Synth.Engine.process が、ブロックの長さで切り替える)。
// どちらも作りたてのプロセッサで、予約を持たせて 1 ブロックだけ描き、JS の音源と比べる。
// 作りたてなので、WebAssembly の乱数の種と JS の種は同じ初期値で、ノイズ波形も一致する
for (const size of [T.wasmBlockSize, T.wasmBlockSize + 904]) {
  const outs = {};
  for (const [k, wasm] of [['js', undefined], ['scalar', { scalar: wasmBytes.scalar }], ['simd', wasmBytes]]) {
    const p = new Processor({ processorOptions: { patches: presetBank, events: initialEvents, wasm } });
    const L = new Float32Array(size), R = new Float32Array(size);
    globalThis.currentFrame = 0;
    p.process([], [[L, R]]);
    outs[k] = [L, R];
  }
  for (const k of ['scalar', 'simd']) {
    let d = 0;
    for (let i = 0; i < size; i++) d = Math.max(d, Math.abs(outs[k][0][i] - outs.js[0][i]), Math.abs(outs[k][1][i] - outs.js[1][i]));
    const peakBig = outs.js[0].reduce((m, v) => Math.max(m, Math.abs(v)), 0);
    console.log(`${size} サンプルのブロック: ${k.padEnd(6)} JS との差の最大 ${d.toExponential(2)} (最大振幅 ${peakBig.toFixed(3)})`);
    // 差が 0 でない、または JS の出力が無音 (入力が不適切) なら失敗
    if (d > 0 || peakBig === 0) ok = false;
  }
}

// ---- 結果
console.log(`\n${BLOCKS} ブロック (音のあったブロック ${nonSilent}、最大振幅 ${peak.toFixed(3)})`);
for (const k of ['scalar', 'simd']) {
  console.log(`JS との差: ${k.padEnd(6)} 不一致のブロック ${bad[k]}、差の最大 ${maxDiff[k].toExponential(2)}`);
  if (bad[k] > 0) ok = false;
}
// 音のあるブロックが少なすぎる (全体の 4 分の 1 未満) ときは、入力が悪いテストなので失敗にする
if (nonSilent < BLOCKS / 4) { ok = false; console.log('✗ 音が出ているブロックが少なすぎる (テストの入力が不適切)'); }
console.log(ok ? '\nOK: すべて一致' : '\nNG');
process.exit(ok ? 0 : 1);
