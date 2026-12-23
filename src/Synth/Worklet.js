// AudioWorkletProcessor を継承したクラスの登録 (処理はすべて PureScript の Synth.Worklet / Synth.Engine)
/* global AudioWorkletProcessor, registerProcessor, sampleRate, currentFrame */
// AudioWorkletProcessor を継承したクラスを登録する。
// コンストラクタで音色・予約の初期値を受け取って処理 (this.h) を作り、port のメッセージはそのまま処理へ渡す。
// process はブロック (通常 128 サンプル) ごとに呼ばれ、出力の左右のバッファに音を足す。true を返して処理を続ける
export const defineProcessor = (name) => (make) => () => {
  registerProcessor(name, class extends AudioWorkletProcessor {
    constructor(options) {
      super();
      const po = (options && options.processorOptions) || {};
      this.h = make(sampleRate)({ patches: po.patches || [], events: po.events || [] })();
      this.port.onmessage = (e) => { if (e.data) this.h.onMessage(e.data)(); };
    }
    process(inputs, outputs) {
      const out = outputs[0];
      if (out[0]) this.h.process(out[0], out[1] || out[0], currentFrame);
      return true;
    }
  });
};
