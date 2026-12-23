// AudioWorkletProcessor を継承したクラスの登録 (処理はすべて PureScript の Synth.Worklet / Synth.Engine)
/* global AudioWorkletProcessor, registerProcessor, sampleRate, currentFrame */

// WebAssembly の音源 (wasm/ の AssemblyScript) を読み込む。bytes は { simd, scalar } (どちらも Uint8Array)。
// SIMD 版 → SIMD なし版の順に試し、どちらも使えなければ null (そのときは JS の音源で計算する)。
// 返すオブジェクトの中身: kind 種類 / x exports / st 全ボイスの状態 (Float64Array) / L, R 出力 (Float32Array) / cap 最大サンプル数 / render(s, e)
const NUM_VOICES = 264, VOICE_STRIDE = 84, OUT_CAP = 4096;
const loadWasm = (bytes) => {
  if (!bytes || typeof WebAssembly === 'undefined') return null;
  const imports = { env: { 'Math.pow': Math.pow, 'Math.exp': Math.exp, abort() { throw new Error('wasm abort'); } } };
  for (const [kind, b] of [['wasm-simd', bytes.simd], ['wasm', bytes.scalar]]) {
    if (!b) continue;
    try {
      const x = new WebAssembly.Instance(new WebAssembly.Module(b), imports).exports;
      const mem = x.memory.buffer;
      return {
        kind, x,
        st: new Float64Array(mem, x.ST.value, NUM_VOICES * VOICE_STRIDE),
        L: new Float32Array(mem, x.OUTL.value, OUT_CAP),
        R: new Float32Array(mem, x.OUTR.value, OUT_CAP),
        cap: OUT_CAP,
        render: x.renderSimd || x.renderScalar,
      };
    } catch (e) { /* 次の候補へ */ }
  }
  return null;
};

// AudioWorkletProcessor を継承したクラスを登録する。
// コンストラクタで音色・予約の初期値を受け取って処理 (this.h) を作り、port のメッセージはそのまま処理へ渡す。
// process はブロック (通常 128 サンプル) ごとに呼ばれ、出力の左右のバッファに音を足す。true を返して処理を続ける。
// どの音源 (wasm-simd / wasm / js) で計算しているかは、作った直後に port で一度だけ知らせる ({ engine: 種類 })
export const defineProcessor = (name) => (make) => () => {
  registerProcessor(name, class extends AudioWorkletProcessor {
    constructor(options) {
      super();
      const po = (options && options.processorOptions) || {};
      const wasm = loadWasm(po.wasm);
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
