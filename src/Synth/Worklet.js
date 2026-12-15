// AudioWorkletProcessor の登録 (処理の中身はすべて PureScript の Synth.Engine)
/* global AudioWorkletProcessor, registerProcessor, sampleRate, currentFrame */
export const registerImpl = (name) => (make) => () => {
  class Processor extends AudioWorkletProcessor {
    constructor(options) {
      super();
      const po = (options && options.processorOptions) || {};
      this.h = make(sampleRate)({ patches: po.patches || [], events: po.events || [] })();
      this.port.onmessage = (e) => { if (e.data) this.h.onMessage(e.data)(); };
    }
    process(inputs, outputs) {
      const out = outputs[0];
      const L = out[0];
      if (!L) return true;
      const R = out[1] || L;
      L.fill(0);
      if (R !== L) R.fill(0);
      this.h.process(L, R, currentFrame);
      return true;
    }
  }
  registerProcessor(name, Processor);
};
