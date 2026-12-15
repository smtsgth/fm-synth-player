// オーディオグラフと音源ワークレット (js/fm-worklet.js の FMProcessorModule) への接続
/* global FMProcessorModule */
const engine = { ctx: null, node: null, master: null, analyser: null, ready: null };
let workletUrl = null;
let scopeBuf = null;

function getWorkletUrl() {
  if (!workletUrl) {
    const src = `(${FMProcessorModule.toString()})();`;
    workletUrl = URL.createObjectURL(new Blob([src], { type: 'text/javascript' }));
  }
  return workletUrl;
}

async function buildGraph(ctx, processorOptions, gain) {
  await ctx.audioWorklet.addModule(getWorkletUrl());
  const node = new AudioWorkletNode(ctx, 'fm-synth', {
    numberOfInputs: 0, numberOfOutputs: 1, outputChannelCount: [2], processorOptions,
  });
  const master = ctx.createGain();
  master.gain.value = gain;
  const comp = ctx.createDynamicsCompressor();
  comp.threshold.value = -10;
  comp.knee.value = 8;
  comp.ratio.value = 4;
  comp.attack.value = 0.003;
  comp.release.value = 0.15;
  node.connect(master);
  master.connect(comp);
  return { node, master, out: comp };
}

// PureScript の音色 (gm / note / pan を常に持つ) を保存・ワークレット用の形にする
export const patchToJS = (isDrum) => (p) => {
  const o = {
    name: p.name, alg: p.alg, fb: p.fb,
    lfo: { freq: p.lfo.freq, pmd: p.lfo.pmd, amd: p.lfo.amd },
    pitch: { start: p.pitch.start, time: p.pitch.time },
    ops: p.ops.map((q) => ({ ar: q.ar, dr: q.dr, sl: q.sl, sr: q.sr, rr: q.rr, tl: q.tl, ks: q.ks, mul: q.mul, dt: q.dt, am: q.am, wave: q.wave })),
  };
  if (isDrum) { o.note = p.note; o.pan = p.pan; }
  if (p.gm >= 0) o.gm = p.gm;
  return o;
};

const toWorkletEvent = (e) => (e.on
  ? { t: e.t, type: 'on', v: e.v, note: e.note, gain: e.gain, pan: e.pan, patch: e.patch }
  : { t: e.t, type: 'off', v: e.v });

// 音声を始める (済んでいれば再開)。準備ができたら onReady
export const ensureImpl = (getPatches) => (getGain) => (onState) => (onError) => (onReady) => () => {
  if (engine.ctx) {
    if (engine.ctx.state === 'suspended') engine.ctx.resume();
    engine.ready.then(() => onReady(), () => {});
    return;
  }
  const ctx = new AudioContext({ latencyHint: 'interactive' });
  engine.ctx = ctx;
  ctx.onstatechange = () => onState();
  engine.ready = (async () => {
    const g = await buildGraph(ctx, { patches: getPatches() }, getGain());
    const analyser = ctx.createAnalyser();
    analyser.fftSize = 2048;
    g.out.connect(analyser);
    analyser.connect(ctx.destination);
    Object.assign(engine, { node: g.node, master: g.master, analyser });
    onState();
  })();
  engine.ready.then(() => onReady(), (e) => onError(e && e.message ? e.message : String(e))());
};

const post = (msg) => { if (engine.node) engine.node.port.postMessage(msg); };
export const postEvents = (evs) => () => { if (evs.length) post({ type: 'events', events: evs.map(toWorkletEvent) }); };
export const postPatch = (id) => (p) => () => post({ type: 'patch', id, patch: p });
export const postPatches = (ps) => () => post({ type: 'patches', patches: ps });
export const postStop = (voices) => () => post({ type: 'stop', voices });
export const postPanic = () => post({ type: 'panic' });

export const currentTime = () => (engine.ctx ? engine.ctx.currentTime : 0);
export const sampleRate = () => (engine.ctx ? engine.ctx.sampleRate : 44100);
export const audioState = () => (engine.ctx ? engine.ctx.state : 'none');
export const hasNode = () => !!engine.node;
export const setMasterGain = (g) => () => {
  if (engine.master) engine.master.gain.setTargetAtTime(g, engine.ctx.currentTime, 0.02);
};
// オシロスコープ用の波形 (音声がまだなければ空)
export const scopeData = () => {
  if (!engine.analyser) return null;
  if (!scopeBuf) scopeBuf = new Float32Array(2048);
  engine.analyser.getFloatTimeDomainData(scopeBuf);
  return scopeBuf;
};
export const bufLength = (b) => b.length;
export const bufAt = (b) => (i) => b[i];

// WAV 書き出し: OfflineAudioContext で描いて 16bit PCM の Blob にする
export const renderWavImpl = (patches) => (events) => (duration) => (gain) => (onDone) => (onError) => () => {
  (async () => {
    const sr = 44100;
    const len = Math.ceil((duration + 2) * sr);
    const off = new OfflineAudioContext(2, len, sr);
    const evs = events.map((e) => toWorkletEvent({ ...e, t: Math.round(e.t * sr) }));
    const g = await buildGraph(off, { patches, events: evs }, gain);
    g.out.connect(off.destination);
    const buf = await off.startRendering();
    return encodeWav(buf);
  })().then((b) => onDone(b)(), (e) => onError(e && e.message ? e.message : String(e))());
};

function encodeWav(buf) {
  const ch = buf.numberOfChannels, n = buf.length, sr = buf.sampleRate;
  const data = new DataView(new ArrayBuffer(44 + n * ch * 2));
  const str = (o, s) => { for (let i = 0; i < s.length; i++) data.setUint8(o + i, s.charCodeAt(i)); };
  str(0, 'RIFF'); data.setUint32(4, 36 + n * ch * 2, true); str(8, 'WAVE');
  str(12, 'fmt '); data.setUint32(16, 16, true); data.setUint16(20, 1, true); data.setUint16(22, ch, true);
  data.setUint32(24, sr, true); data.setUint32(28, sr * ch * 2, true); data.setUint16(32, ch * 2, true); data.setUint16(34, 16, true);
  str(36, 'data'); data.setUint32(40, n * ch * 2, true);
  const chans = [];
  for (let c = 0; c < ch; c++) chans.push(buf.getChannelData(c));
  let o = 44;
  for (let i = 0; i < n; i++) {
    for (let c = 0; c < ch; c++) {
      const v = Math.min(1, Math.max(-1, chans[c][i]));
      data.setInt16(o, v < 0 ? v * 0x8000 : v * 0x7fff, true);
      o += 2;
    }
  }
  return new Blob([data], { type: 'audio/wav' });
}

// 保存された音色 (JSON) を読む: 数でないもの・無いものは NaN、am は -1 (無い) / 0 / 1
const num = (v) => (v != null && v !== '' && Number.isFinite(+v) ? +v : NaN);
const looseOne = (p) => {
  p = p && typeof p === 'object' ? p : {};
  const lfo = p.lfo || {}, pitch = p.pitch || {};
  const ops = [];
  for (let i = 0; i < 4; i++) {
    const s = (Array.isArray(p.ops) && p.ops[i]) || {};
    ops.push({
      ar: num(s.ar), dr: num(s.dr), sr: num(s.sr), rr: num(s.rr), sl: num(s.sl), tl: num(s.tl), ks: num(s.ks), mul: num(s.mul), dt: num(s.dt),
      am: s.am == null ? -1 : s.am ? 1 : 0, wave: num(s.wave),
    });
  }
  return {
    name: p.name ? String(p.name) : '', alg: num(p.alg), fb: num(p.fb),
    freq: num(lfo.freq), pmd: num(lfo.pmd), amd: num(lfo.amd), start: num(pitch.start), time: num(pitch.time),
    ops, note: num(p.note), pan: num(p.pan),
  };
};
// JSON の文字列 → 音色の配列 (配列でなければ null)
export const parseLooseBank = (s) => {
  try {
    const arr = JSON.parse(s);
    if (!Array.isArray(arr)) return null;
    return arr.map((p) => (p == null ? null : looseOne(p)));
  } catch (e) { return null; }
};
export const stringifyBank = (ps) => (pretty) => JSON.stringify(ps, null, pretty ? 1 : undefined);
