// 自動生成 (gen.mjs)。直接は編集しない。
// 状態の配置は src/Synth/Engine.purs の「状態の配置」と同じ (ボイス 1 つ = 84 個の f64、オペレータ 1 つ = 16 個)。

export const ST: i32 = 65536;                       // f64[264 * 84]  全ボイスの状態
export const EXP: i32 = ST + 264 * 84 * 8;          // f64[6145]      減衰 (dB) → 振幅の表
export const ROUT: i32 = EXP + 6145 * 8;            // f64[128]       アルゴリズムの係数
export const TAB: i32 = ROUT + 128 * 8;             // f32[5 * 4097]  波形表
export const OUTL: i32 = (TAB + 5 * 4097 * 4 + 15) & ~15; // f32[4096]  出力の左 (最大 4096 サンプル)
export const OUTR: i32 = OUTL + 16384;                    // f32[4096]  出力の右
export const SEED: i32 = OUTR + 16384;                // i32            ノイズの乱数 (xorshift32)

const VS: i32 = 84;
let SR: f64 = 44100.0;
export function init(sr: f64): void { SR = sr; }

@inline function rd(i: i32): f64 { return load<f64>(ST + (i << 3)); }
@inline function wr(i: i32, x: f64): void { store<f64>(ST + (i << 3), x); }
@inline function opAt(v: i32, k: i32): i32 { return v * VS + 20 + k * 16; }

function rnd(): f64 {
  let s = load<i32>(SEED);
  s ^= s << 13;
  s ^= s >>> 17;
  s ^= s << 5;
  store<i32>(SEED, s);
  return <f64>s / 2147483648.0;
}

@inline function nextStage(sg: f64): f64 { return sg == 1.0 ? 2.0 : sg == 2.0 ? 3.0 : 0.0; }
@inline function stageAdd(sg: f64, dr: f64, sr: f64, rr: f64): f64 {
  return sg == 2.0 ? dr : sg == 3.0 ? sr : sg == 4.0 ? rr : 0.0;
}
@inline function stageLim(sg: f64, sl: f64): f64 {
  return sg == 1.0 ? 0.0 : sg == 2.0 ? sl : sg == 0.0 ? f64.POSITIVE_INFINITY : 96.0;
}

// 波形表 0 番 (サイン) の線形補間 (LFO 用)
function lfoSine(p: f64): f64 {
  const x = (p - floor<f64>(p)) * 4096.0;
  const i = <i32>x;
  const a = <f64>load<f32>(TAB + (i << 2));
  return a + (<f64>load<f32>(TAB + (i << 2), 4) - a) * (x - <f64>i);
}

// LFO とピッチエンベロープを dt 秒進めて、このブロックのピッチ倍率 PM と AM の深さ AMATT を出す (区間ごとに 1 回、スカラ)
let PM: f64 = 1.0;
let AMATT: f64 = 0.0;
function prep(v: i32, dt: f64): void {
  const b = v * VS;
  const lfoFreq = rd(b + 11);
  const pmd = rd(b + 12);
  const amd = rd(b + 13);
  const lfoOn: bool = lfoFreq > 0.0 && (pmd > 0.0 || amd > 0.0);
  let l = 0.0;
  if (lfoOn) {
    const ph = rd(b + 10) + lfoFreq * dt;
    wr(b + 10, ph - floor<f64>(ph));
    l = lfoSine(ph);
  }
  let peg = 1.0;
  const pegStart = rd(b + 14);
  if (pegStart != 0.0) {
    const t = rd(b + 16);
    const tc = rd(b + 15);
    wr(b + 16, t + dt);
    peg = Math.pow(2.0, pegStart * Math.exp(-t / tc) / 12.0);
  }
  PM = (lfoOn ? Math.pow(2.0, l * pmd / 1200.0) : 1.0) * peg;
  AMATT = lfoOn ? (1.0 - l) * 0.5 * amd : 0.0;
}

// ボイス v のサンプル s〜e-1 を出力に足す (Engine.purs の render)
function render(v: i32, s: i32, e: i32): void {
  const b = v * VS;
  const dt = <f64>(e - s) / SR;
  prep(v, dt);
  const pm = PM;
  const amAtt = AMATT;

  const o1 = opAt(v, 0);
  const inc1 = rd(o1 + 1) * pm;
  const ar1 = rd(o1 + 4);
  const dr1 = rd(o1 + 5);
  const sr1 = rd(o1 + 6);
  const rr1 = rd(o1 + 7);
  const sl1 = rd(o1 + 8);
  const tl1 = rd(o1 + 9);
  const am1 = rd(o1 + 10) * amAtt;
  const tab1 = <i32>rd(o1 + 11);
  const nz1: bool = rd(o1 + 12) != 0.0;
  let ph1 = rd(o1);
  let en1 = rd(o1 + 2);
  let sg1 = rd(o1 + 3);
  let np1 = rd(o1 + 13);
  let nv1 = rd(o1 + 14);
  let ad1 = stageAdd(sg1, dr1, sr1, rr1);
  let mu1 = sg1 == 1.0 ? ar1 : 0.0;
  let li1 = stageLim(sg1, sl1);
  let y1 = 0.0;
  const o2 = opAt(v, 1);
  const inc2 = rd(o2 + 1) * pm;
  const ar2 = rd(o2 + 4);
  const dr2 = rd(o2 + 5);
  const sr2 = rd(o2 + 6);
  const rr2 = rd(o2 + 7);
  const sl2 = rd(o2 + 8);
  const tl2 = rd(o2 + 9);
  const am2 = rd(o2 + 10) * amAtt;
  const tab2 = <i32>rd(o2 + 11);
  const nz2: bool = rd(o2 + 12) != 0.0;
  let ph2 = rd(o2);
  let en2 = rd(o2 + 2);
  let sg2 = rd(o2 + 3);
  let np2 = rd(o2 + 13);
  let nv2 = rd(o2 + 14);
  let ad2 = stageAdd(sg2, dr2, sr2, rr2);
  let mu2 = sg2 == 1.0 ? ar2 : 0.0;
  let li2 = stageLim(sg2, sl2);
  let y2 = 0.0;
  const o3 = opAt(v, 2);
  const inc3 = rd(o3 + 1) * pm;
  const ar3 = rd(o3 + 4);
  const dr3 = rd(o3 + 5);
  const sr3 = rd(o3 + 6);
  const rr3 = rd(o3 + 7);
  const sl3 = rd(o3 + 8);
  const tl3 = rd(o3 + 9);
  const am3 = rd(o3 + 10) * amAtt;
  const tab3 = <i32>rd(o3 + 11);
  const nz3: bool = rd(o3 + 12) != 0.0;
  let ph3 = rd(o3);
  let en3 = rd(o3 + 2);
  let sg3 = rd(o3 + 3);
  let np3 = rd(o3 + 13);
  let nv3 = rd(o3 + 14);
  let ad3 = stageAdd(sg3, dr3, sr3, rr3);
  let mu3 = sg3 == 1.0 ? ar3 : 0.0;
  let li3 = stageLim(sg3, sl3);
  let y3 = 0.0;
  const o4 = opAt(v, 3);
  const inc4 = rd(o4 + 1) * pm;
  const ar4 = rd(o4 + 4);
  const dr4 = rd(o4 + 5);
  const sr4 = rd(o4 + 6);
  const rr4 = rd(o4 + 7);
  const sl4 = rd(o4 + 8);
  const tl4 = rd(o4 + 9);
  const am4 = rd(o4 + 10) * amAtt;
  const tab4 = <i32>rd(o4 + 11);
  const nz4: bool = rd(o4 + 12) != 0.0;
  let ph4 = rd(o4);
  let en4 = rd(o4 + 2);
  let sg4 = rd(o4 + 3);
  let np4 = rd(o4 + 13);
  let nv4 = rd(o4 + 14);
  let ad4 = stageAdd(sg4, dr4, sr4, rr4);
  let mu4 = sg4 == 1.0 ? ar4 : 0.0;
  let li4 = stageLim(sg4, sl4);
  let y4 = 0.0;
  const alg = <i32>rd(b + 6);
  const fbs = rd(b + 7) * 0.5;
  const gain = rd(b + 2) * 0.3;
  const gL = rd(b + 3) * gain;
  const gR = rd(b + 4) * gain;
  const r = ROUT + ((alg * 16) << 3);
  const m21 = load<f64>(r, 3 * 8) * 2.0;
  const m31 = load<f64>(r, 6 * 8) * 2.0;
  const m32 = load<f64>(r, 7 * 8) * 2.0;
  const m41 = load<f64>(r, 9 * 8) * 2.0;
  const m42 = load<f64>(r, 10 * 8) * 2.0;
  const m43 = load<f64>(r, 11 * 8) * 2.0;
  const w1 = load<f64>(r, 12 * 8);
  const w2 = load<f64>(r, 13 * 8);
  const w3 = load<f64>(r, 14 * 8);
  const w4 = load<f64>(r, 15 * 8);
  let fb1 = rd(b + 8);
  let fb2 = rd(b + 9);
  for (let i = s; i < e; i++) {

    // ---- OP1: エンベロープ → 波形表の線形補間 → 位相を進める → (ノイズ)
    {
      const g0 = sg1;
      const e0 = en1;
      const x = e0 + ad1 - (e0 + 1.0) * mu1;
      const done = g0 == 1.0 ? x <= li1 : x >= li1;
      const e1 = done ? li1 : x;
      const att = e1 + tl1 + am1;
      en1 = e1;
      if (done) {
        const g1 = nextStage(g0);
        sg1 = g1;
        ad1 = stageAdd(g1, dr1, sr1, rr1);
        mu1 = g1 == 1.0 ? ar1 : 0.0;
        li1 = stageLim(g1, sl1);
      }
      const p = ph1;
      const pm = p + ((fb1 + fb2) * fbs);
      const tx = (pm - floor<f64>(pm)) * 4096.0;
      const ti = <i32>tx;
      const tp = TAB + ((tab1 + ti) << 2);
      const ta = <f64>load<f32>(tp);
      const wv = ta + (<f64>load<f32>(tp, 4) - ta) * (tx - <f64>ti);
      y1 = (g0 == 0.0 || att >= 96.0) ? 0.0
        : (nz1 ? nv1 : wv) * load<f64>(EXP + ((<i32>(att * 64.0 + 0.5)) << 3));
      const pn = p + inc1;
      ph1 = pn >= 1.0 ? pn - 1.0 : pn;
      if (nz1) {
        const q = np1 + inc1 * 4.0;
        if (q >= 1.0) { np1 = q - floor<f64>(q); nv1 = rnd(); }
        else np1 = q;
      }
    }
    const c1 = y1;
    fb2 = fb1;
    fb1 = c1;

    // ---- OP2: エンベロープ → 波形表の線形補間 → 位相を進める → (ノイズ)
    {
      const g0 = sg2;
      const e0 = en2;
      const x = e0 + ad2 - (e0 + 1.0) * mu2;
      const done = g0 == 1.0 ? x <= li2 : x >= li2;
      const e1 = done ? li2 : x;
      const att = e1 + tl2 + am2;
      en2 = e1;
      if (done) {
        const g1 = nextStage(g0);
        sg2 = g1;
        ad2 = stageAdd(g1, dr2, sr2, rr2);
        mu2 = g1 == 1.0 ? ar2 : 0.0;
        li2 = stageLim(g1, sl2);
      }
      const p = ph2;
      const pm = p + (m21 * c1);
      const tx = (pm - floor<f64>(pm)) * 4096.0;
      const ti = <i32>tx;
      const tp = TAB + ((tab2 + ti) << 2);
      const ta = <f64>load<f32>(tp);
      const wv = ta + (<f64>load<f32>(tp, 4) - ta) * (tx - <f64>ti);
      y2 = (g0 == 0.0 || att >= 96.0) ? 0.0
        : (nz2 ? nv2 : wv) * load<f64>(EXP + ((<i32>(att * 64.0 + 0.5)) << 3));
      const pn = p + inc2;
      ph2 = pn >= 1.0 ? pn - 1.0 : pn;
      if (nz2) {
        const q = np2 + inc2 * 4.0;
        if (q >= 1.0) { np2 = q - floor<f64>(q); nv2 = rnd(); }
        else np2 = q;
      }
    }
    const c2 = y2;

    // ---- OP3: エンベロープ → 波形表の線形補間 → 位相を進める → (ノイズ)
    {
      const g0 = sg3;
      const e0 = en3;
      const x = e0 + ad3 - (e0 + 1.0) * mu3;
      const done = g0 == 1.0 ? x <= li3 : x >= li3;
      const e1 = done ? li3 : x;
      const att = e1 + tl3 + am3;
      en3 = e1;
      if (done) {
        const g1 = nextStage(g0);
        sg3 = g1;
        ad3 = stageAdd(g1, dr3, sr3, rr3);
        mu3 = g1 == 1.0 ? ar3 : 0.0;
        li3 = stageLim(g1, sl3);
      }
      const p = ph3;
      const pm = p + (m31 * c1 + m32 * c2);
      const tx = (pm - floor<f64>(pm)) * 4096.0;
      const ti = <i32>tx;
      const tp = TAB + ((tab3 + ti) << 2);
      const ta = <f64>load<f32>(tp);
      const wv = ta + (<f64>load<f32>(tp, 4) - ta) * (tx - <f64>ti);
      y3 = (g0 == 0.0 || att >= 96.0) ? 0.0
        : (nz3 ? nv3 : wv) * load<f64>(EXP + ((<i32>(att * 64.0 + 0.5)) << 3));
      const pn = p + inc3;
      ph3 = pn >= 1.0 ? pn - 1.0 : pn;
      if (nz3) {
        const q = np3 + inc3 * 4.0;
        if (q >= 1.0) { np3 = q - floor<f64>(q); nv3 = rnd(); }
        else np3 = q;
      }
    }
    const c3 = y3;

    // ---- OP4: エンベロープ → 波形表の線形補間 → 位相を進める → (ノイズ)
    {
      const g0 = sg4;
      const e0 = en4;
      const x = e0 + ad4 - (e0 + 1.0) * mu4;
      const done = g0 == 1.0 ? x <= li4 : x >= li4;
      const e1 = done ? li4 : x;
      const att = e1 + tl4 + am4;
      en4 = e1;
      if (done) {
        const g1 = nextStage(g0);
        sg4 = g1;
        ad4 = stageAdd(g1, dr4, sr4, rr4);
        mu4 = g1 == 1.0 ? ar4 : 0.0;
        li4 = stageLim(g1, sl4);
      }
      const p = ph4;
      const pm = p + (m41 * c1 + m42 * c2 + m43 * c3);
      const tx = (pm - floor<f64>(pm)) * 4096.0;
      const ti = <i32>tx;
      const tp = TAB + ((tab4 + ti) << 2);
      const ta = <f64>load<f32>(tp);
      const wv = ta + (<f64>load<f32>(tp, 4) - ta) * (tx - <f64>ti);
      y4 = (g0 == 0.0 || att >= 96.0) ? 0.0
        : (nz4 ? nv4 : wv) * load<f64>(EXP + ((<i32>(att * 64.0 + 0.5)) << 3));
      const pn = p + inc4;
      ph4 = pn >= 1.0 ? pn - 1.0 : pn;
      if (nz4) {
        const q = np4 + inc4 * 4.0;
        if (q >= 1.0) { np4 = q - floor<f64>(q); nv4 = rnd(); }
        else np4 = q;
      }
    }
    const c4 = y4;
    const out = w1 * c1 + w2 * c2 + w3 * c3 + w4 * c4;
    const pl = OUTL + (i << 2);
    const pr = OUTR + (i << 2);
    store<f32>(pl, <f32>(<f64>load<f32>(pl) + out * gL));
    store<f32>(pr, <f32>(<f64>load<f32>(pr) + out * gR));
  }

  wr(o1, ph1); wr(o1 + 2, en1); wr(o1 + 3, sg1); wr(o1 + 13, np1); wr(o1 + 14, nv1);
  wr(o2, ph2); wr(o2 + 2, en2); wr(o2 + 3, sg2); wr(o2 + 13, np2); wr(o2 + 14, nv2);
  wr(o3, ph3); wr(o3 + 2, en3); wr(o3 + 3, sg3); wr(o3 + 13, np3); wr(o3 + 14, nv3);
  wr(o4, ph4); wr(o4 + 2, en4); wr(o4 + 3, sg4); wr(o4 + 13, np4); wr(o4 + 14, nv4);
  wr(b + 8, fb1);
  wr(b + 9, fb2);
  if (sg1 == 0.0 && sg2 == 0.0 && sg3 == 0.0 && sg4 == 0.0) wr(b, 0.0);
}

// 出力バッファの先頭 n サンプルを 0 に戻す (ブロックの始めに呼ぶ)
export function clearOut(n: i32): void {
  memory.fill(OUTL, 0, n << 2);
  memory.fill(OUTR, 0, n << 2);
}

// 区間 [s, e) を描いて出力に足す。鳴っているボイスだけ計算する (Engine.purs の process の内側のループ)。
// 発音・消音の予約の時刻でブロックを区切るため、1 ブロックのうちに区間を変えて何回も呼ばれる
export function renderScalar(s: i32, e: i32): void {
  for (let v = 0; v < 264; v++) {
    if (rd(v * VS) != 0.0) render(v, s, e);
  }
}

export function processBlock(n: i32): void {
  clearOut(n);
  renderScalar(0, n);
}


export function activeVoices(): i32 {
  let c = 0;
  for (let v = 0; v < 264; v++) if (rd(v * VS) != 0.0) c++;
  return c;
}
