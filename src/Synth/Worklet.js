// AudioWorkletProcessor を継承したクラスの登録 (処理はすべて PureScript の Synth.Worklet / Synth.Engine)
// と、WebAssembly の音源の読み込み。
// このファイルはワークレットの中 (AudioWorkletGlobalScope) で動く。そこにある AudioWorkletProcessor・registerProcessor・
// sampleRate (サンプルレート)・currentFrame (いまのブロックの先頭のサンプルフレーム) は、下の global 指定で使う名前
/* global AudioWorkletProcessor, registerProcessor, sampleRate, currentFrame */

// 【WebAssembly の音源の読み込み】
// bytes は { simd, scalar } (どちらも Uint8Array。メインスレッドが processorOptions で渡す。Audio.js 参照)。
// SIMD 版 → SIMD なし版の順に試し、最初に読み込めたものを返す。どちらも使えなければ null
// (そのときは Engine が従来どおり JS で計算する)。
//   ・SIMD 版は、SIMD に対応していないブラウザでは new WebAssembly.Module の時点で CompileError になる → 次の候補 (SIMD なし版) へ
//   ・WebAssembly 自体が無い環境 (typeof WebAssembly が 'undefined') や、bytes が渡されなかったとき (?wasm=0 など) も null
//   ・new WebAssembly.Module は同期的にコンパイルする。メインスレッドには、同期コンパイルできるモジュールの大きさの制限
//     (Chromium では 4 KB) があるが、ワークレットの中では、この音源 (SIMD 版で約 14 KB) が Chromium で同期コンパイルできることを確かめてある。
//     ほかのブラウザで同期コンパイルできなかった場合は、下の try / catch で次の候補になり、最後は JS の音源になる (音は出る)
//   ・imports の Math.pow / Math.exp は、音源が呼ぶ JS の関数 (JS 版と計算結果をビット単位で一致させるため。wasm/gen.mjs 参照)。
//     abort は AssemblyScript の異常終了の通知 (通常は呼ばれない)
// 返すオブジェクトの中身:
//   kind   音源の種類 ('wasm-simd' か 'wasm')。画面に出す名前
//   x      WebAssembly の exports (ST・EXP・ROUT・TAB・SEED などのメモリの位置、clearOut・renderSimd などの関数、memory)
//   st     全ボイスの状態の配列 (WebAssembly のメモリの上の Float64Array。Engine の st になる)
//   L, R   出力の左・右 (WebAssembly のメモリの上の Float32Array。長さは sizes.blockSize)
//   cap    1 ブロックに描ける最大サンプル数 (= sizes.blockSize)
//   render 区間 [s, e) を描く関数 (SIMD 版なら renderSimd、SIMD なし版なら renderScalar)
// 配列は、メモリの上に 1 度だけ作る (メモリは増えないので、ずっと有効)。
// sizes は Synth.Worklet が渡す { stateLength 状態の配列の長さ, blockSize 出力の上限 }。wasm/gen.mjs も同じ定数
// (コンパイルした Synth.Types・Synth.Engine) からメモリを配置するので、大きさは食い違わない
const loadWasm = (bytes, sizes) => {
  if (!bytes || typeof WebAssembly === 'undefined') return null;
  const imports = { env: { 'Math.pow': Math.pow, 'Math.exp': Math.exp, abort() { throw new Error('wasm abort'); } } };
  for (const [kind, b] of [['wasm-simd', bytes.simd], ['wasm', bytes.scalar]]) {
    if (!b) continue;
    try {
      const x = new WebAssembly.Instance(new WebAssembly.Module(b), imports).exports;
      const mem = x.memory.buffer;
      return {
        kind, x,
        st: new Float64Array(mem, x.ST.value, sizes.stateLength),
        L: new Float32Array(mem, x.OUTL.value, sizes.blockSize),
        R: new Float32Array(mem, x.OUTR.value, sizes.blockSize),
        cap: sizes.blockSize,
        render: x.renderSimd || x.renderScalar,
      };
    } catch (e) { /* 次の候補へ */ }
  }
  return null;
};

// 【クラスの登録】
// AudioWorkletProcessor を継承したクラスを登録する。name はプロセッサ名 (processorName)、sizes は WebAssembly の配列の大きさ、make は PureScript の Synth.Worklet.main が渡す、
// サンプルレートと初期値から処理 (Handlers: onMessage と process) を作る関数。
// コンストラクタは、AudioWorkletNode をメインスレッドで作ったときに、ワークレットのスレッドで呼ばれる。
//   processorOptions … メインスレッドが渡した初期値 { patches 音色, events 発音の予約, wasm 音源のバイト列 (無いこともある) }
//   ・WebAssembly が読み込めたら、その音源を処理に渡す (loadWasm)。読み込めなければ null を渡し、Engine が JS で計算する
//   ・port のメッセージ (メインスレッドからの Events / SetPatch / Stop / Panic など) は、そのまま処理へ渡す
//   ・どの音源 (wasm-simd / wasm / js) で計算しているかを、作った直後に port で一度だけメインスレッドへ知らせる ({ engine: 種類 })。
//     メインスレッドは受け取って、画面の「音声」の表示 (title) に出す。port のメッセージは、メインスレッドが受信の登録をする前に
//     送っても、登録されるまで保持されるので、取りこぼさない
// process はブロック (通常 128 サンプル) ごとに呼ばれ、出力の左右のバッファに音を足す。true を返して処理を続ける。
// 出力が 1 チャンネルしかないとき (out[1] が無いとき) は、左のバッファを右にも渡す。
// 【注意】 ステレオの出力 (左右が別のバッファ) のとき、WebAssembly 版と JS 版の出力は一致する。
// 左右が同じバッファの場合は、足す順序が違うので、丸めの分だけずれることがある (実際には、出力は常にステレオ 2 チャンネルで作っている)。
export const defineProcessor = (name) => (sizes) => (make) => () => {
  registerProcessor(name, class extends AudioWorkletProcessor {
    constructor(options) {
      super();
      const po = (options && options.processorOptions) || {};
      const wasm = loadWasm(po.wasm, sizes);
      this.h = make(sampleRate)({ patches: po.patches || [], events: po.events || [], wasm })();
      this.port.onmessage = (e) => { if (e.data) this.h.onMessage(e.data)(); };
      this.port.postMessage({ engine: wasm ? wasm.kind : 'js' });
    }
    process(inputs, outputs) {
      const out = outputs[0];
      if (out[0]) this.h.process(out[0], out[1] || out[0], currentFrame);
      return true;
    }
  });
};
