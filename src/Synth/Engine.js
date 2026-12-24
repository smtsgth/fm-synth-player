// WebAssembly の音源を呼ぶ薄い接続 (src/Synth/Engine.purs の foreign import の実体)。
// w は Synth/Worklet.js の loadWasm が作ったオブジェクト { kind, x, st, L, R, cap, render }。
// 呼ぶ回数が多い (ブロックごとに、区間の数 + 2 回) ので、PureScript 側は EffectFn (引数をまとめて渡す形) にしてあり、
// ここも引数をそのまま受け取る普通の関数で書く

// 全ボイスの状態の配列 / 1 ブロックの最大サンプル数
export const wasmState = (w) => w.st;
export const wasmCapacity = (w) => w.cap;

// 表をメモリへ写す。x.EXP / x.ROUT / x.TAB は WebAssembly のメモリの中の、それぞれの表を置く場所 (バイト位置。wasm/gen.mjs の配置)。
// 窓 (Float64Array / Float32Array) を作って set で一括コピーする。長さは、それぞれの領域にぴったり収まる
// (収まっているかは tools/test_wasm.mjs が確かめる)。
// ノイズの乱数の種 seed は JS 版 (Engine.purs の noiseSeed) をそのまま受け取る (WAV の結果が JS 版と一致するように)。
// x.init(sr) はサンプルレートを渡す (区間の長さを秒にするためだけに使う)
export const wasmSetup = (w, expTab, routing, tables, sr, seed) => {
  const x = w.x, buf = x.memory.buffer;
  new Float64Array(buf, x.EXP.value, expTab.length).set(expTab);
  new Float64Array(buf, x.ROUT.value, routing.length).set(routing);
  new Float32Array(buf, x.TAB.value, tables.length).set(tables);
  new Int32Array(buf, x.SEED.value, 1)[0] = seed;
  x.init(sr);
};

// ブロックの始め: 出力 (先頭 n サンプル) を 0 に戻す
export const wasmBegin = (w, n) => { w.x.clearOut(n); };

// 区間 [s, e) を描く。w.render は、SIMD 版なら renderSimd、SIMD なし版なら renderScalar (Worklet.js が選ぶ)
export const wasmRender = (w, s, e) => { w.render(s, e); };

// ブロックの終わり: 出力 (WebAssembly のメモリ上の Float32Array) を、ワークレットの出力へ足す。
// += は倍精度で足してから Float32Array が単精度に丸めるので、0 に足すなら値はそのまま写る
export const wasmFinish = (w, outL, outR, n) => {
  const l = w.L, r = w.R;
  for (let i = 0; i < n; i++) { outL[i] += l[i]; outR[i] += r[i]; }
};
