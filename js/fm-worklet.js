/*
 * fm-worklet.js — 4オペレータ FM 音源エンジン (AudioWorkletProcessor)
 *
 * プロセッサ全体を FMProcessorModule() の中に置き、ページ側で
 * Function.prototype.toString() から Blob URL を作って読み込む。
 * こうすると index.html をファイルとして直接開いた (file://) 場合でも動く。
 *
 * 音源モデル (YM2203/YM2612 系の OPN を簡略化し、拡張したもの)
 *   - 1 ボイス = 4 オペレータ、8 種類のアルゴリズム、OP1 のセルフフィードバック
 *   - エンベロープ: AR / DR / SL / SR / RR (dB 領域で計算)、TL、キースケール
 *   - MUL (周波数倍率)、DT (デチューン)、LFO によるビブラート / トレモロ (AM)
 *   - オペレータ波形: サイン / ハーフサイン / 絶対値サイン / 矩形 / ノコギリ / ノイズ
 *   - ピッチエンベロープ (発音直後の音程が指数カーブで元に戻る。ドラムのピッチ下降用)
 *
 * メインスレッドとのやりとり (port.postMessage)
 *   {type:'patch',   id, patch}           音色の登録・更新 (鳴っているボイスにも反映)
 *   {type:'patches', patches:[...]}       音色をすべて入れ替え
 *   {type:'events',  events:[...]}        イベントの予約 (t = サンプルフレーム、0 は即時)
 *       {t, type:'on',  v, note, gain, pan, patch}
 *       {t, type:'off', v}
 *   {type:'stop',    voices:[...]}        指定ボイスの予約を破棄してリリース
 *   {type:'panic'}                        全予約破棄・全ボイス即停止
 */
function FMProcessorModule() {
  'use strict';

  const SIZE = 4096;
  const NUM_VOICES = 152;
  const ENV_MAX = 96;                 // これ以上の減衰 (dB) は無音として扱う
  const MOD_INDEX = 2.0;              // フルスケールのモジュレータ出力 = ±2 周期 (4π rad) の位相変調
  const DB_TO_LIN = Math.LN10 / 20;
  const OUT_SCALE = 0.3;              // キャリア出力の基準レベル
  const DT_CENTS = 2.5;               // DT 1 段あたりのデチューン量
  const NOISE_RATE = 4;               // ノイズの更新頻度 = オペレータ周波数 × この値
  const WAVE_NOISE = 5;

  const OFF = 0, ATTACK = 1, DECAY = 2, SUSTAIN = 3, RELEASE = 4;

  // ---- 波形テーブル (直流成分を除き、矩形・ノコギリは倍音を制限して折り返しを抑える)
  function table(fn) {
    const t = new Float32Array(SIZE + 1);
    for (let i = 0; i <= SIZE; i++) t[i] = fn((i % SIZE) / SIZE);
    return t;
  }
  const TAU = Math.PI * 2;
  const TABLES = [
    table((x) => Math.sin(TAU * x)),
    table((x) => Math.max(0, Math.sin(TAU * x)) * 1.6 - 1 / Math.PI * 1.6),
    table((x) => (Math.abs(Math.sin(TAU * x)) - 2 / Math.PI) * 2.2),
    table((x) => { let s = 0; for (let k = 1; k <= 15; k += 2) s += Math.sin(TAU * k * x) / k; return s * (4 / Math.PI) * 0.85; }),
    table((x) => { let s = 0; for (let k = 1; k <= 16; k++) s += ((k & 1) ? 1 : -1) * Math.sin(TAU * k * x) / k; return s * (2 / Math.PI) * 0.85; }),
  ];
  const SINE = TABLES[0];

  let seed = 0x2545f491;
  function rnd() { // xorshift32 → [-1, 1)
    seed ^= seed << 13; seed ^= seed >>> 17; seed ^= seed << 5;
    return (seed | 0) / 2147483648;
  }

  function osc(p) { // LFO 用のサイン
    p -= Math.floor(p);
    const x = p * SIZE, i = x | 0, a = SINE[i];
    return a + (SINE[i + 1] - a) * (x - i);
  }
  // オペレータ o の波形を位相 p (単位: 周期) で読む
  function wv(o, p) {
    if (o.noise) return o.nv;
    p -= Math.floor(p);
    const t = o.tab, x = p * SIZE, i = x | 0, a = t[i];
    return a + (t[i + 1] - a) * (x - i);
  }
  function advance(o, inc) {
    const p = o.phase + inc;
    o.phase = p >= 1 ? p - 1 : p;
    if (o.noise) {
      o.nph += inc * NOISE_RATE;
      if (o.nph >= 1) { o.nph -= Math.floor(o.nph); o.nv = rnd(); }
    }
  }

  // レート値 (0〜31、+2 で速度 2 倍) → 時間
  function attackSeconds(rate) {
    if (rate <= 0) return Infinity;
    if (rate >= 31) return 0;
    return 8 * Math.pow(2, -(rate - 1) / 2);
  }
  function decaySeconds(rate) { // 96 dB 落ちるまでの時間
    if (rate <= 0) return Infinity;
    return 16 * Math.pow(2, -(Math.min(rate, 31) - 1) / 2);
  }
  function dbPerSample(rate) {
    const t = decaySeconds(rate);
    return t === Infinity ? 0 : ENV_MAX / (t * sampleRate);
  }

  function fallbackPatch() {
    const op = (tl) => ({ ar: 31, dr: 0, sr: 0, rr: 8, sl: 0, tl, ks: 0, mul: 1, dt: 0, am: false, wave: 0 });
    return { alg: 7, fb: 0, lfo: { freq: 0, pmd: 0, amd: 0 }, pitch: { start: 0, time: 0.05 }, ops: [op(0), op(127), op(127), op(127)] };
  }
  const FALLBACK = fallbackPatch();

  function makeOp() {
    return {
      phase: 0, inc: 0, env: ENV_MAX, stage: OFF, arK: 0, drD: 0, srD: 0, rrD: 0, slDb: 0, tlDb: 0, am: false,
      tab: SINE, noise: false, nph: 0, nv: 0,
    };
  }

  class Voice {
    constructor() {
      this.active = false;
      this.note = 60;
      this.gain = 0;
      this.panL = Math.SQRT1_2;
      this.panR = Math.SQRT1_2;
      this.patchId = 0;
      this.alg = 7;
      this.fbScale = 0;
      this.fb1 = 0;
      this.fb2 = 0;
      this.lfoPhase = 0;
      this.lfoFreq = 0;
      this.pmd = 0;
      this.amd = 0;
      this.pegStart = 0;
      this.pegTime = 0.05;
      this.pegT = 0;
      this.ops = [makeOp(), makeOp(), makeOp(), makeOp()];
    }
  }

  // 音色パラメータからボイスの演算用の値を計算する (エンベロープの段階や位相は維持)
  function applyPatch(v, p) {
    v.alg = (p.alg | 0) & 7;
    v.fbScale = p.fb > 0 ? Math.pow(2, p.fb - 6) : 0; // FB7 = 2 周期 (4π)、FB1 = 1/32 周期 (π/16)
    const lfo = p.lfo || {};
    v.lfoFreq = +lfo.freq || 0;
    v.pmd = +lfo.pmd || 0;
    v.amd = +lfo.amd || 0;
    const pitch = p.pitch || {};
    v.pegStart = +pitch.start || 0;
    v.pegTime = Math.max(0.001, +pitch.time || 0.05);
    const freq = 440 * Math.pow(2, (v.note - 69) / 12);
    const ksOct = Math.max(0, (v.note - 36) / 12);
    for (let k = 0; k < 4; k++) {
      const o = v.ops[k];
      const q = (p.ops && p.ops[k]) || FALLBACK.ops[k];
      const ratio = q.mul > 0 ? q.mul : 0.5;
      o.inc = (freq * ratio * Math.pow(2, ((q.dt || 0) * DT_CENTS) / 1200)) / sampleRate;
      const boost = ksOct * (q.ks || 0) * 0.5; // キースケール: 高音ほどエンベロープが速い
      const ta = attackSeconds(q.ar > 0 ? q.ar + boost : 0);
      o.arK = ta === 0 ? 1 : ta === Infinity ? 0 : Math.min(1, 4.6 / (ta * sampleRate));
      o.drD = dbPerSample(q.dr > 0 ? q.dr + boost : 0);
      o.srD = dbPerSample(q.sr > 0 ? q.sr + boost : 0);
      o.rrD = dbPerSample(q.rr * 2 + 1 + boost);
      o.slDb = q.sl >= 15 ? 93 : q.sl * 3;
      o.tlDb = q.tl * 0.75;
      o.am = !!q.am;
      const w = q.wave | 0;
      o.noise = w === WAVE_NOISE;
      o.tab = TABLES[w] || SINE;
    }
  }

  // エンベロープを 1 サンプル進めて、TL・AM を含めた線形ゲインを返す
  function envGain(o, amAtt) {
    switch (o.stage) {
      case ATTACK:
        o.env -= (o.env + 1) * o.arK; // 指数カーブで 0 dB へ (OPN 風の上に凸なアタック)
        if (o.env <= 0) { o.env = 0; o.stage = DECAY; }
        break;
      case DECAY:
        o.env += o.drD;
        if (o.env >= o.slDb) { o.env = o.slDb; o.stage = SUSTAIN; }
        break;
      case SUSTAIN:
        o.env += o.srD;
        if (o.env >= ENV_MAX) { o.env = ENV_MAX; o.stage = OFF; }
        break;
      case RELEASE:
        o.env += o.rrD;
        if (o.env >= ENV_MAX) { o.env = ENV_MAX; o.stage = OFF; }
        break;
      default:
        return 0;
    }
    const att = o.env + o.tlDb + (o.am ? amAtt : 0);
    return att >= ENV_MAX ? 0 : Math.exp(-att * DB_TO_LIN);
  }

  class FMProcessor extends AudioWorkletProcessor {
    constructor(options) {
      super();
      this.patches = new Map();
      this.voices = [];
      for (let i = 0; i < NUM_VOICES; i++) this.voices.push(new Voice());
      this.queue = [];
      const po = (options && options.processorOptions) || {};
      if (Array.isArray(po.patches)) po.patches.forEach((p, i) => this.patches.set(i, p));
      if (Array.isArray(po.events)) this.enqueue(po.events);
      this.port.onmessage = (e) => this.onMessage(e.data);
    }

    onMessage(m) {
      if (!m) return;
      switch (m.type) {
        case 'patch':
          this.patches.set(m.id, m.patch);
          for (const v of this.voices) if (v.active && v.patchId === m.id) applyPatch(v, m.patch);
          break;
        case 'patches':
          this.patches.clear();
          m.patches.forEach((p, i) => this.patches.set(i, p));
          for (const v of this.voices) if (v.active) applyPatch(v, this.patchOf(v.patchId));
          break;
        case 'events':
          this.enqueue(m.events);
          break;
        case 'stop': {
          const set = new Set(m.voices);
          this.queue = this.queue.filter((e) => !set.has(e.v));
          for (const i of set) if (this.voices[i]) this.noteOff(this.voices[i]);
          break;
        }
        case 'panic':
          this.queue = [];
          for (const v of this.voices) {
            v.active = false;
            for (const o of v.ops) { o.stage = OFF; o.env = ENV_MAX; }
          }
          break;
      }
    }

    enqueue(events) {
      for (const e of events) this.queue.push(e);
      // 同時刻ならノートオフを先に処理する (同じボイスの次の音を消さないため)
      this.queue.sort((a, b) => a.t - b.t || (a.type === 'off' ? 0 : 1) - (b.type === 'off' ? 0 : 1));
    }

    patchOf(id) {
      return this.patches.get(id) || this.patches.get(0) || FALLBACK;
    }

    handle(e) {
      const v = this.voices[e.v];
      if (!v) return;
      if (e.type === 'on') this.noteOn(v, e);
      else if (e.type === 'off') this.noteOff(v);
    }

    noteOn(v, e) {
      const silent = !v.active;
      v.patchId = e.patch | 0;
      v.note = e.note;
      v.gain = e.gain == null ? 1 : e.gain;
      const pan = e.pan == null ? 64 : Math.min(127, Math.max(0, e.pan));
      const th = (pan / 127) * (Math.PI / 2);
      v.panL = Math.cos(th);
      v.panR = Math.sin(th);
      applyPatch(v, this.patchOf(v.patchId));
      for (const o of v.ops) {
        if (silent) { o.phase = 0; o.env = ENV_MAX; } // 鳴っている途中の再発音では位相を保ってクリックを避ける
        o.stage = ATTACK;
      }
      if (silent) { v.fb1 = 0; v.fb2 = 0; v.lfoPhase = 0; }
      v.pegT = 0;
      v.active = true;
    }

    noteOff(v) {
      for (const o of v.ops) if (o.stage !== OFF) o.stage = RELEASE;
    }

    render(v, L, R, s, e) {
      const n = e - s;
      let pm = 1, amAtt = 0;
      if (v.lfoFreq > 0 && (v.pmd > 0 || v.amd > 0)) {
        v.lfoPhase += (v.lfoFreq * n) / sampleRate;
        v.lfoPhase -= Math.floor(v.lfoPhase);
        const l = osc(v.lfoPhase);
        pm = Math.pow(2, (l * v.pmd) / 1200);
        amAtt = (1 - l) * 0.5 * v.amd;
      }
      if (v.pegStart !== 0) {
        pm *= Math.pow(2, (v.pegStart * Math.exp(-v.pegT / v.pegTime)) / 12);
        v.pegT += n / sampleRate;
      }
      const o1 = v.ops[0], o2 = v.ops[1], o3 = v.ops[2], o4 = v.ops[3];
      const i1 = o1.inc * pm, i2 = o2.inc * pm, i3 = o3.inc * pm, i4 = o4.inc * pm;
      const alg = v.alg, fbs = v.fbScale, M = MOD_INDEX;
      const gL = v.panL * v.gain * OUT_SCALE, gR = v.panR * v.gain * OUT_SCALE;
      let fb1 = v.fb1, fb2 = v.fb2;

      for (let i = s; i < e; i++) {
        const g1 = envGain(o1, amAtt), g2 = envGain(o2, amAtt), g3 = envGain(o3, amAtt), g4 = envGain(o4, amAtt);
        const p1 = o1.phase, p2 = o2.phase, p3 = o3.phase, p4 = o4.phase;

        const c1 = wv(o1, p1 + (fb1 + fb2) * 0.5 * fbs) * g1;
        fb2 = fb1; fb1 = c1;
        let c2, c3, c4, out;
        switch (alg) {
          case 0: // 1→2→3→4
            c2 = wv(o2, p2 + c1 * M) * g2; c3 = wv(o3, p3 + c2 * M) * g3; c4 = wv(o4, p4 + c3 * M) * g4;
            out = c4; break;
          case 1: // (1+2)→3→4
            c2 = wv(o2, p2) * g2; c3 = wv(o3, p3 + (c1 + c2) * M) * g3; c4 = wv(o4, p4 + c3 * M) * g4;
            out = c4; break;
          case 2: // (1 + (2→3))→4
            c2 = wv(o2, p2) * g2; c3 = wv(o3, p3 + c2 * M) * g3; c4 = wv(o4, p4 + (c1 + c3) * M) * g4;
            out = c4; break;
          case 3: // ((1→2) + 3)→4
            c2 = wv(o2, p2 + c1 * M) * g2; c3 = wv(o3, p3) * g3; c4 = wv(o4, p4 + (c2 + c3) * M) * g4;
            out = c4; break;
          case 4: // (1→2) + (3→4)
            c2 = wv(o2, p2 + c1 * M) * g2; c3 = wv(o3, p3) * g3; c4 = wv(o4, p4 + c3 * M) * g4;
            out = c2 + c4; break;
          case 5: // 1→(2, 3, 4)
            c2 = wv(o2, p2 + c1 * M) * g2; c3 = wv(o3, p3 + c1 * M) * g3; c4 = wv(o4, p4 + c1 * M) * g4;
            out = c2 + c3 + c4; break;
          case 6: // (1→2) + 3 + 4
            c2 = wv(o2, p2 + c1 * M) * g2; c3 = wv(o3, p3) * g3; c4 = wv(o4, p4) * g4;
            out = c2 + c3 + c4; break;
          default: // 1 + 2 + 3 + 4
            c2 = wv(o2, p2) * g2; c3 = wv(o3, p3) * g3; c4 = wv(o4, p4) * g4;
            out = c1 + c2 + c3 + c4; break;
        }

        advance(o1, i1); advance(o2, i2); advance(o3, i3); advance(o4, i4);

        L[i] += out * gL;
        R[i] += out * gR;
      }
      v.fb1 = fb1;
      v.fb2 = fb2;
      if (o1.stage === OFF && o2.stage === OFF && o3.stage === OFF && o4.stage === OFF) v.active = false;
    }

    process(inputs, outputs) {
      const out = outputs[0];
      const L = out[0];
      if (!L) return true;
      const R = out[1] || L;
      const n = L.length;
      L.fill(0);
      if (R !== L) R.fill(0);

      // イベント時刻でブロックを分割してサンプル単位で正確に発音する
      let s = 0;
      while (s < n) {
        const q = this.queue;
        while (q.length && q[0].t <= currentFrame + s) this.handle(q.shift());
        let e = n;
        if (q.length) {
          const d = q[0].t - currentFrame;
          if (d < e) e = d;
        }
        for (const v of this.voices) if (v.active) this.render(v, L, R, s, e);
        s = e;
      }
      return true;
    }
  }

  registerProcessor('fm-synth', FMProcessor);
}
