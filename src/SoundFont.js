// SoundFont 再生で使う、ブラウザの機能への薄い接続。どの波形をどう鳴らすかは SoundFont.purs が決める
export const newView = (buffer) => new DataView(buffer);
export const byteLength = (view) => view.byteLength;
export const u8 = (view) => (i) => view.getUint8(i);
export const i8 = (view) => (i) => view.getInt8(i);
export const u16 = (view) => (i) => view.getUint16(i, true);
export const i16 = (view) => (i) => view.getInt16(i, true);
export const u32 = (view) => (i) => view.getUint32(i, true);
// 4 文字の名札 (チャンク名) と、0 で終わる名前
export const tag = (view) => (i) => String.fromCharCode(view.getUint8(i), view.getUint8(i + 1), view.getUint8(i + 2), view.getUint8(i + 3));

// 16bit の波形 (view の offset バイト目から frames 個) を AudioBuffer にする。AudioBuffer はどのコンテキストでも使える
export const sampleBuffer = (view) => (offset) => (frames) => (rate) => () => {
  const buffer = new AudioBuffer({ length: frames, numberOfChannels: 1, sampleRate: rate });
  const out = buffer.getChannelData(0);
  for (let i = 0; i < frames; i++) out[i] = view.getInt16(offset + i * 2, true) / 32768;
  return buffer;
};

// 波形の作り置き (同じ波形は 1 回だけ AudioBuffer にする)
export const newCache = () => new Map();
export const cached = (cache) => (key) => (make) => () => {
  let v = cache.get(key);
  if (v === undefined) cache.set(key, (v = make()));
  return v;
};

const curves = new Map();
const tremoloCurve = (db) => {
  let curve = curves.get(db);
  if (!curve) {
    curve = Float32Array.from({ length: 257 }, (_, i) => Math.pow(10, ((i / 128 - 1) * db) / 20) - 1);
    curves.set(db, curve);
  }
  return curve;
};

// 時刻 t に 1 つの波形を鳴らし始める。つなぎ方は、波形 → (ローパス) → エンベロープ → (音量の揺れ) → 消音 → 定位 → out。
// LFO は三角波の発振器で、深さを決める GainNode を通して、音程・フィルタ・音量のつまみに足し込む。
// 消音を別のノードにするので、アタックや減衰の途中で離しても、そのときの大きさから消えていく
export const startVoice = (ctx) => (out) => (buffer) => (p) => (t) => () => {
  const source = ctx.createBufferSource();
  source.buffer = buffer;
  source.playbackRate.value = p.speed;
  if (p.loop) {
    source.loop = true;
    source.loopStart = p.loopStart;
    source.loopEnd = p.loopEnd;
  }
  const env = ctx.createGain();
  const g = env.gain;
  const attackStart = t + p.delay;
  const holdStart = attackStart + p.attack;
  const decayStart = holdStart + p.hold;
  g.setValueAtTime(0, t);
  g.setValueAtTime(0, attackStart);
  g.linearRampToValueAtTime(p.gain, holdStart);
  g.setValueAtTime(p.gain, decayStart);
  g.exponentialRampToValueAtTime(p.gain * p.sustain, decayStart + p.decay);
  const release = ctx.createGain();
  const panner = ctx.createStereoPanner();
  panner.pan.value = p.pan;
  let head = source;
  const lfos = [];
  const lfo = (freq, delay) => {
    const osc = ctx.createOscillator();
    osc.type = 'triangle';
    osc.frequency.value = freq;
    osc.start(t + delay);
    lfos.push(osc);
    return osc;
  };
  const send = (osc, depth, param) => {
    if (depth === 0) return;
    const amount = ctx.createGain();
    amount.gain.value = depth;
    osc.connect(amount);
    amount.connect(param);
  };
  if (p.vibPitch !== 0) send(lfo(p.vibFreq, p.vibDelay), p.vibPitch, source.detune);
  const mod = p.lfoPitch !== 0 || p.lfoCutoff !== 0 || p.lfoVolume !== 0 ? lfo(p.lfoFreq, p.lfoDelay) : null;
  if (mod) send(mod, p.lfoPitch, source.detune);
  if (p.cutoff > 0) {
    const filter = ctx.createBiquadFilter();
    filter.type = 'lowpass';
    filter.frequency.value = Math.min(p.cutoff, ctx.sampleRate / 2);
    filter.Q.value = p.q;
    if (p.envCents !== 0) {
      const d = filter.detune;
      const open = t + p.envDelay + p.envAttack;
      d.setValueAtTime(0, t);
      d.setValueAtTime(0, t + p.envDelay);
      d.linearRampToValueAtTime(p.envCents, open);
      d.setValueAtTime(p.envCents, open + p.envHold);
      d.linearRampToValueAtTime(p.envSustain, open + p.envHold + p.envDecay);
    }
    if (mod) send(mod, p.lfoCutoff, filter.detune);
    head.connect(filter);
    head = filter;
  }
  head.connect(env);
  if (p.lfoVolume !== 0) {
    // dB で揺らすので、三角波 (-1〜1) を「掛ける大きさ - 1」に変えてから、大きさ 1 のつまみに足す
    const tremolo = ctx.createGain();
    const shaper = ctx.createWaveShaper();
    shaper.curve = tremoloCurve(p.lfoVolume);
    mod.connect(shaper);
    shaper.connect(tremolo.gain);
    env.connect(tremolo);
    tremolo.connect(release);
  } else env.connect(release);
  release.connect(panner);
  panner.connect(out);
  source.onended = () => {
    stopAll(lfos);
    panner.disconnect();
  };
  source.start(t);
  // 繰り返さない波形は、最後まで鳴ったら終わる
  const end = p.loop ? Infinity : t + buffer.duration / p.speed;
  if (!p.loop) stopAll(lfos, end);
  return { source, lfos, release: release.gain, releaseAt: Infinity, start: t, end };
};
// 発振器を時刻 at (省くと今) に止める
const stopAll = (lfos, at) => {
  for (const osc of lfos) try { osc.stop(at); } catch (e) { /* もう止まっている */ }
};

// 時刻 t から seconds 秒で小さくして止める (60 dB 下がるまで)
export const releaseVoice = (voice) => (t) => (seconds) => () => {
  const at = Math.max(t, voice.start);
  // もう消え始めている音は、そのままにする。まだ先の消音は、取り消して早い方にする
  if (at >= voice.end || at >= voice.releaseAt) return;
  voice.release.cancelScheduledValues(0);
  voice.release.setValueAtTime(1, at);
  voice.release.exponentialRampToValueAtTime(0.001, at + seconds);
  voice.releaseAt = at;
  voice.end = at + seconds;
  voice.source.stop(voice.end);
  stopAll(voice.lfos, voice.end);
};
export const killVoice = (voice) => () => {
  voice.end = 0;
  voice.source.onended = null;
  try { voice.source.stop(); } catch (e) { /* もう止まっている */ }
  voice.source.disconnect();
  stopAll(voice.lfos);
};
export const voiceStart = (voice) => voice.start;
export const voiceEnd = (voice) => () => voice.end;

// オフラインの書き出しを step 秒ごとに一時停止して、そのたびに k(区間の番号) を呼ぶ (startRendering の前に呼んでおく)
export const onEachStep = (ctx) => (step) => (count) => (k) => () => {
  for (let i = 1; i < count; i++) ctx.suspend(i * step).then(() => { k(i)(); ctx.resume(); });
};

// 選ばれたファイルの中身を ArrayBuffer で読む (大きいファイルを数の配列にしないため)
export const readBuffer = (file) => (ok) => (ng) => () => {
  file.arrayBuffer().then((b) => ok(b)(), (e) => ng(String(e))());
};

// ---- 開いた SoundFont の保存 (IndexedDB。1 つだけ保存し、次に開いたファイルで置き換える)
const DB = 'fm-synth-player', STORE = 'soundfont', KEY = 'current';
// run(store) の操作を 1 つして、書き込みが終わったら ok(結果)。失敗は ng(理由)
const withStore = (mode, run, ok, ng) => {
  const failed = (e) => ng(String((e && (e.message || e.name)) || e));
  try {
    const open = indexedDB.open(DB, 1);
    open.onupgradeneeded = () => open.result.createObjectStore(STORE);
    open.onerror = () => failed(open.error);
    open.onsuccess = () => {
      const db = open.result;
      try {
        const tx = db.transaction(STORE, mode);
        const request = run(tx.objectStore(STORE));
        tx.oncomplete = () => { db.close(); ok(request.result); };
        tx.onabort = () => { db.close(); failed(tx.error); };
      } catch (e) { db.close(); failed(e); }
    };
  } catch (e) { failed(e); }
};
export const storeSaved = (name) => (data) => (ok) => (ng) => () => {
  withStore('readwrite', (s) => s.put({ name, data }, KEY), () => ok(), (e) => ng(e)());
};
// 保存が無いとき・読めないときは、何もしない
export const loadSaved = (ok) => () => {
  withStore('readonly', (s) => s.get(KEY), (v) => { if (v) ok(v.name)(v.data)(); }, () => {});
};
export const removeSaved = (ok) => (ng) => () => {
  withStore('readwrite', (s) => s.delete(KEY), () => ok(), (e) => ng(e)());
};
