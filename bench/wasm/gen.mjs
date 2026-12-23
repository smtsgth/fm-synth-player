// AssemblyScript のソース (assembly/engine.ts) を生成する。
// src/Synth/Engine.purs の render / opSample / process を 1 対 1 で写したもの。
// オペレータ 4 つ分の計算は同じ形なので、テンプレートで 4 回展開する (関数に分けると状態をメモリ経由で渡すことになり、遅くなる)。
import { writeFileSync } from 'node:fs';

const op = (n, md) => `
    // ---- OP${n}: エンベロープ → 波形表の線形補間 → 位相を進める → (ノイズ)
    {
      const g0 = sg${n};
      const e0 = en${n};
      const x = e0 + ad${n} - (e0 + 1.0) * mu${n};
      const done = g0 == 1.0 ? x <= li${n} : x >= li${n};
      const e1 = done ? li${n} : x;
      const att = e1 + tl${n} + am${n};
      en${n} = e1;
      if (done) {
        const g1 = nextStage(g0);
        sg${n} = g1;
        ad${n} = stageAdd(g1, dr${n}, sr${n}, rr${n});
        mu${n} = g1 == 1.0 ? ar${n} : 0.0;
        li${n} = stageLim(g1, sl${n});
      }
      const p = ph${n};
      const pm = p + (${md});
      const tx = (pm - floor<f64>(pm)) * 4096.0;
      const ti = <i32>tx;
      const tp = TAB + ((tab${n} + ti) << 2);
      const ta = <f64>load<f32>(tp);
      const wv = ta + (<f64>load<f32>(tp, 4) - ta) * (tx - <f64>ti);
      y${n} = (g0 == 0.0 || att >= 96.0) ? 0.0
        : (nz${n} ? nv${n} : wv) * load<f64>(EXP + ((<i32>(att * 64.0 + 0.5)) << 3));
      const pn = p + inc${n};
      ph${n} = pn >= 1.0 ? pn - 1.0 : pn;
      if (nz${n}) {
        const q = np${n} + inc${n} * 4.0;
        if (q >= 1.0) { np${n} = q - floor<f64>(q); nv${n} = rnd(); }
        else np${n} = q;
      }
    }`;

const load = (n) => `
  const o${n} = opAt(v, ${n - 1});
  const inc${n} = rd(o${n} + 1) * pm;
  const ar${n} = rd(o${n} + 4);
  const dr${n} = rd(o${n} + 5);
  const sr${n} = rd(o${n} + 6);
  const rr${n} = rd(o${n} + 7);
  const sl${n} = rd(o${n} + 8);
  const tl${n} = rd(o${n} + 9);
  const am${n} = rd(o${n} + 10) * amAtt;
  const tab${n} = <i32>rd(o${n} + 11);
  const nz${n}: bool = rd(o${n} + 12) != 0.0;
  let ph${n} = rd(o${n});
  let en${n} = rd(o${n} + 2);
  let sg${n} = rd(o${n} + 3);
  let np${n} = rd(o${n} + 13);
  let nv${n} = rd(o${n} + 14);
  let ad${n} = stageAdd(sg${n}, dr${n}, sr${n}, rr${n});
  let mu${n} = sg${n} == 1.0 ? ar${n} : 0.0;
  let li${n} = stageLim(sg${n}, sl${n});
  let y${n} = 0.0;`;

const save = (n) => `
  wr(o${n}, ph${n}); wr(o${n} + 2, en${n}); wr(o${n} + 3, sg${n}); wr(o${n} + 13, np${n}); wr(o${n} + 14, nv${n});`;

const src = `// 自動生成 (gen.mjs)。直接は編集しない。
// 状態の配置は src/Synth/Engine.purs の「状態の配置」と同じ (ボイス 1 つ = 84 個の f64、オペレータ 1 つ = 16 個)。

export const ST: i32 = 65536;                       // f64[264 * 84]  全ボイスの状態
export const EXP: i32 = ST + 264 * 84 * 8;          // f64[6145]      減衰 (dB) → 振幅の表
export const ROUT: i32 = EXP + 6145 * 8;            // f64[128]       アルゴリズムの係数
export const TAB: i32 = ROUT + 128 * 8;             // f32[5 * 4097]  波形表
export const OUTL: i32 = (TAB + 5 * 4097 * 4 + 15) & ~15; // f32[128]
export const OUTR: i32 = OUTL + 512;
export const SEED: i32 = OUTR + 512;                // i32            ノイズの乱数 (xorshift32)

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

// ボイス v のサンプル s〜e-1 を出力に足す (Engine.purs の render)
function render(v: i32, s: i32, e: i32): void {
  const b = v * VS;
  const dt = <f64>(e - s) / SR;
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
  const pm = (lfoOn ? Math.pow(2.0, l * pmd / 1200.0) : 1.0) * peg;
  const amAtt = lfoOn ? (1.0 - l) * 0.5 * amd : 0.0;
${[1, 2, 3, 4].map(load).join('')}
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
${op(1, '(fb1 + fb2) * fbs')}
    const c1 = y1;
    fb2 = fb1;
    fb1 = c1;
${op(2, 'm21 * c1')}
    const c2 = y2;
${op(3, 'm31 * c1 + m32 * c2')}
    const c3 = y3;
${op(4, 'm41 * c1 + m42 * c2 + m43 * c3')}
    const c4 = y4;
    const out = w1 * c1 + w2 * c2 + w3 * c3 + w4 * c4;
    const pl = OUTL + (i << 2);
    const pr = OUTR + (i << 2);
    store<f32>(pl, <f32>(<f64>load<f32>(pl) + out * gL));
    store<f32>(pr, <f32>(<f64>load<f32>(pr) + out * gR));
  }
${[1, 2, 3, 4].map(save).join('')}
  wr(b + 8, fb1);
  wr(b + 9, fb2);
  if (sg1 == 0.0 && sg2 == 0.0 && sg3 == 0.0 && sg4 == 0.0) wr(b, 0.0);
}

// 1 ブロック (n サンプル) を描く。出力はここで 0 に戻してから足す。鳴っているボイスだけ計算する (Engine.purs の process)
export function processBlock(n: i32): void {
  memory.fill(OUTL, 0, n << 2);
  memory.fill(OUTR, 0, n << 2);
  for (let v = 0; v < 264; v++) {
    if (rd(v * VS) != 0.0) render(v, 0, n);
  }
}

export function activeVoices(): i32 {
  let c = 0;
  for (let v = 0; v < 264; v++) if (rd(v * VS) != 0.0) c++;
  return c;
}
`;
writeFileSync(new URL('./assembly/engine.ts', import.meta.url), src);
console.log('generated', src.length, 'bytes');
