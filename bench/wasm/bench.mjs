// =====================================================================================================================
// 音声合成の速度ベンチ: JS 版 (いまの本番と同じビルド) と WebAssembly 版 (AssemblyScript。スカラ版と SIMD 版) の速さ比べ
// =====================================================================================================================
//   npm run build && npm run bench:wasm [ブロック数]   (output-es/engine-simd.wasm と output-es/ の JS を使う。既定は 1500 ブロック)
//
// 【何をするか】
//   同じ状態から同じイベントで始めて、1 ブロック (128 サンプル) ずつ描き、(1) 出力の差と (2) かかった時間を出す。
//   時間は、実時間 (描いた長さ) に対する割合でも出す。100% を超えると、再生に間に合わない。
//   実機 (スマートフォンなど) の絶対値はここの値と違うので、比の目安として見る (bench/wasm/README.md 参照)。
//
// 【JS 版と WebAssembly 版を、どう同じ状態から始めるか】
//   ① JS 版でエンジンを作り (create)、t=0 の発音の予約だけ処理して (runDue)、全ボイスの状態 (eng.st) を作る
//   ② WebAssembly 版の状態は、①の eng.st の写しをメモリへ置いて作る (startWasm)。表も、Engine.purs が作ったものを写す
//   アプリの本番では、WebAssembly 版は状態をメモリの上に直接持つ (Engine.purs の wasmState)。ここは、比べるために別々に動かしたいので、写して始める。
//   以降は、同じブロックを JS 版・WebAssembly スカラ版・WebAssembly SIMD 版のそれぞれで描く。
import { readFileSync } from 'node:fs';
import { execFileSync } from 'node:child_process';

// ---- 準備
// JS 版を、本番と同じ esbuild の設定 (まとめる・--minify-syntax・--minify-whitespace) でまとめ直して読み込む (jsengine.entry.mjs 参照)。
// 条件をそろえないと、JS 版が本番より遅く (または速く) 測れてしまう。まとめた結果は bench/wasm/build/ に置く (.gitignore 済み)
const here = new URL('.', import.meta.url).pathname;
const root = new URL('../../', import.meta.url).pathname;
execFileSync('npx', ['esbuild', '--bundle', '--format=esm', '--minify-syntax', '--minify-whitespace', '--target=es2020',
  here + 'jsengine.entry.mjs', '--outfile=' + here + 'build/jsengine.mjs'], { cwd: root, stdio: ['ignore', 'ignore', 'inherit'] });
const J = await import(here + 'build/jsengine.mjs');
// WebAssembly は SIMD 版 (engine-simd.wasm) を読み込む。この 1 つに、スカラ版 (processBlock) と SIMD 版 (processBlockSimd) の
// 両方の関数が入っているので、2 つとも測れる (SIMD なし専用の engine.wasm は、中身がスカラ版と同じなのでここでは使わない)
const wasmBytes = readFileSync(root + 'output-es/engine-simd.wasm');
const mod = await WebAssembly.compile(wasmBytes);

// SR はサンプルレート、N は 1 ブロックのサンプル数 (Web Audio の標準)、BLOCKS は描くブロックの数 (コマンドの引数で変えられる)
const SR = 44100, N = 128;
const BLOCKS = Number(process.argv[2] || 1500);
// 全ノートオフの時刻 (サンプルフレーム)。ブロックの境目 (512 ブロック目の頭) に置いて、
// JS 版 (予約したイベント) と WebAssembly 版 (状態を直接書き換え。noteOffAll) が、同じ瞬間に切れるようにする
const NOFF = 512 * N;

// ---- 場面
// 持続する音色 (減衰しない: dr = sr = 0)。4 オペレータが全部鳴り続けるので、最悪のケースになる。
//   op(mul, tl, wave) は 1 つのオペレータ (mul 周波数の倍率、tl 音量の減衰 (大きいほど小さい)、wave 波形の番号)。
//   sustained(alg) は 4 オペレータをアルゴリズム alg で並べた音色
const op = (mul, tl, wave = 0) => ({ ar: 31, dr: 0, sr: 0, rr: 8, sl: 0, tl, ks: 0, mul, dt: 0, am: false, wave });
const sustained = (alg) => ({ name: 'sus', alg, fb: 5, lfo: { freq: 0, pmd: 0, amd: 0 }, pitch: { start: 0, time: 0.05 },
  ops: [op(1, 20), op(2, 30, 1), op(3, 25, 2), op(1, 0)], gm: -1, note: 60, pan: 64 });
// 持続音に、LFO (ビブラート・トレモロ) とピッチエンベロープを付けたもの。ブロックごとの pow / exp の呼び出しも測れる
const lfoPatch = { ...sustained(4), lfo: { freq: 5, pmd: 15, amd: 6 }, pitch: { start: 3, time: 0.2 } };

// 場面の一覧: patches 使う音色、voices 同時に鳴らすボイス数 (134 = 実際の曲で鳴る多めの数)、
// patchOf ボイス番号 → 音色番号、release false なら消音しない (最後まで全部が鳴り続ける)
const scenarios = {
  // 実際の音色 (GM の 0〜127 番を順に割り当て)。減衰して消えていくので、後半は軽くなる
  'GM音色 134音': { patches: J.presetBank, voices: 134, patchOf: (v) => v % 128 },
  // 減衰しない 4 オペレータ (最悪ケース。止めないので、最後まで 134 音が鳴りつづける)
  '持続音 134音': { patches: [sustained(4), sustained(0), sustained(7), sustained(5)], voices: 134, patchOf: (v) => v % 4, release: false },
  // LFO とピッチエンベロープ付き (ブロックごとの pow / exp の呼び出しも含む)
  '持続+LFO 134音': { patches: [lfoPatch], voices: 134, patchOf: () => 0, release: false },
};

// 場面の発音・消音の予約を作る。ボイス v は t=0 に、音程 40〜79 (7 ずつずらす)・パンを散らして発音し、
// release が false でなければ、NOFF で消音する
function makeEvents(sc) {
  const ev = [];
  for (let v = 0; v < sc.voices; v++) {
    ev.push({ t: 0, on: true, v, note: 40 + ((v * 7) % 40), gain: 0.5, pan: (v * 13) % 128, patch: sc.patchOf(v) });
    if (sc.release !== false) ev.push({ t: NOFF, on: false, v, note: 0, gain: 0, pan: 64, patch: 0 });
  }
  return ev;
}

// ---- JS 版: エンジンを作り、t=0 の発音だけ処理して状態を作る
// create の第 2 引数 J.Nothing は「WebAssembly なし」(JS の音源だけで計算する)。
// runDue(eng)(0) は、時刻 0 までの予約を処理する (発音: 音色から各ボイスのパラメータを計算して、eng.st に書く)
function startJs(sc) {
  const eng = J.create(SR)(J.Nothing)({ patches: sc.patches, events: makeEvents(sc) })();
  J.runDue(eng)(0)();
  return eng;
}

// ---- WebAssembly 版: JS 版と同じ状態の写しをメモリに置く
// 新しいインスタンス (= 新しいメモリ) を作り、JS 版の状態 (eng.st)・表・乱数の種を写して、サンプルレートを渡す。
// 返すもの: x (exports)、L / R (出力のバッファ。メモリの上の窓)、st (状態の配列。ノートオフの書き換えに使う)。
// imports の Math.pow / Math.exp は、JS のものを渡す (JS 版と計算結果をビット単位で一致させるため。wasm/gen.mjs 参照)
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

// 全ノートオフ。JS 版は予約したイベントで切り、WebAssembly 版は状態を直接書き換える。
// やることは Engine.purs の noteOff と同じ: 止まっていない (段階が stOff でない) オペレータを、リリース (stRelease) へ移す。
// 状態の位置: ボイス v のオペレータ k の段階 = v * voiceStride + opBase + k * opStride + oStage (Engine.purs の opAt と oStage)
function noteOffAll(w) {
  for (let v = 0; v < J.numVoices; v++) for (let k = 0; k < J.opCount; k++) {
    const o = v * J.voiceStride + J.opBase + k * J.opStride + J.oStage;
    if (w.st[o] !== J.stOff) w.st[o] = J.stRelease;
  }
}

// 中央値 (外れ値に強い。7 回の繰り返しの代表値に使う) と、ミリ秒の表示
const median = (a) => [...a].sort((p, q) => p - q)[a.length >> 1];
const fmt = (ms) => ms.toFixed(1).padStart(7) + ' ms';

// 1 つの場面を測る。(1) 出力の一致の確認 → (2) 時間の測定 → (3) 結果の表示
function run(sc, name) {
  // ---- (1) 正しさの確認: 同じブロックを JS 版・WASM(スカラ)・WASM(SIMD) で描いて、JS 版との出力の差の最大値を取る。
  // ブロック 512 で全ノートオフ (JS 版は予約したイベントで、WebAssembly 版は noteOffAll で、同じ時刻に切る)。
  // ここは時間を測らない (出力の比較のほうが重いため)
  let eng = startJs(sc);
  let ws = startWasm(eng), wv = startWasm(eng);
  const L = new Float32Array(N), R = new Float32Array(N);
  let dScalar = 0, dSimd = 0, peak = 0;
  const act0 = ws.x.activeVoices(); // 最初に鳴っているボイス数 (表示用)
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
  const actEnd = wv.x.activeVoices(); // 最後に鳴っているボイス数 (表示用)

  // ---- (2) 速度: 同じ作業を 7 回繰り返して中央値を取る (1 回ごとに、新しい状態から始める)。
  // timed は WebAssembly 版の 1 回分: mk() で新しい状態を作ってから、時間を測りながら BLOCKS ブロックを描く。
  // 状態を作る時間 (mk) は測らない。JS 版も、エンジンを作る (startJs) 時間は測らない
  const timeJs = [], timeScalar = [], timeSimd = [];
  const timed = (list, fn, mk) => {
    const w = mk();
    const t0 = performance.now();
    for (let b = 0; b < BLOCKS; b++) fn(w, b);
    list.push(performance.now() - t0);
  };
  for (let rep = 0; rep < 7; rep++) {
    // JS 版 (出力バッファを 0 に戻す時間も含む。ワークレットの process と同じ)
    eng = startJs(sc);
    const t0 = performance.now();
    for (let b = 0; b < BLOCKS; b++) { L.fill(0); R.fill(0); J.process(eng)(L)(R)(b * N)(); }
    timeJs.push(performance.now() - t0);
    // WebAssembly スカラ版 / SIMD 版 (processBlock* は、出力を 0 に戻すところから含む)
    timed(timeScalar, (w, b) => { if (b === 512 && sc.release !== false) noteOffAll(w); w.x.processBlock(N); }, () => startWasm(startJs(sc)));
    timed(timeSimd, (w, b) => { if (b === 512 && sc.release !== false) noteOffAll(w); w.x.processBlockSimd(N); }, () => startWasm(startJs(sc)));
  }

  // ---- (3) 表示: 実時間 (描いた長さ) に対する割合と、JS 版との比
  const mj = median(timeJs), ms = median(timeScalar), mv = median(timeSimd);
  const budget = (BLOCKS * N / SR) * 1000; // 実時間 (ms)
  const pct = (ms_) => (ms_ / budget * 100).toFixed(1).padStart(5) + '%';
  console.log(`\n■ ${name}  (${BLOCKS} ブロック = ${(budget / 1000).toFixed(1)} 秒分、鳴っているボイス ${act0} → ${actEnd}、最大振幅 ${peak.toFixed(3)})`);
  console.log(`  JS            ${fmt(mj)}   実時間の ${pct(mj)}`);
  console.log(`  WASM スカラ   ${fmt(ms)}   実時間の ${pct(ms)}   JS の ${(mj / ms).toFixed(2)} 倍   出力の差の最大 ${dScalar.toExponential(2)}`);
  console.log(`  WASM SIMD     ${fmt(mv)}   実時間の ${pct(mv)}   JS の ${(mj / mv).toFixed(2)} 倍 (スカラの ${(ms / mv).toFixed(2)} 倍)   出力の差の最大 ${dSimd.toExponential(2)}`);
}

// ---- 実行: すべての場面を順に測る
console.log(`Node ${process.version}  サンプルレート ${SR}  ブロック ${N}  1 ブロックの持ち時間 ${(N / SR * 1000).toFixed(2)} ms`);
for (const [name, sc] of Object.entries(scenarios)) run(sc, name);
