// AssemblyScript のソース (assembly/engine.ts と engine-scalar.ts) を生成する。
// src/Synth/Engine.purs の render / opSample / process を 1 対 1 で写したもの。
// オペレータ 4 つ分の計算は同じ形なので、テンプレートで 4 回展開する (関数に分けると状態をメモリ経由で渡すことになり、遅くなる)。
import { writeFileSync } from 'node:fs';

// メモリ配置の大きさ。表の長さは Engine.purs が作るもの (expTab / routing / tables) と一致していなければならない
// (一致は tools/test_wasm.mjs が確かめる)
const NUM_VOICES = 264; // Synth.Types の numVoices
const VOICE_STRIDE = 84; // Engine.purs の voiceStride
const EXP_N = 6146; // expTab の長さ: 減衰 0〜96 dB を 1/64 dB 刻みにした 6144 + 2 要素 (0〜6145 番)
const ROUT_N = 128; // routing の長さ: 8 アルゴリズム × 16 個
const TAB_N = 5 * 4097; // tables の長さ: 波形 5 種類 × (4096 + 補間用の 1)
const OUT_CAP = 4096; // 出力バッファ 1 本の最大サンプル数 (Worklet.js の OUT_CAP と同じ)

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


// ---------------------------------------------------------------- SIMD 版: 2 ボイスを f64x2 の 2 レーンで同時に計算する
const lane = (n, L) => `
      if (i64x2.extract_lane(done${n}, ${L}) != 0) {
        const g1 = nextStage(f64x2.extract_lane(g0${n}, ${L}));
        sg${n} = f64x2.replace_lane(sg${n}, ${L}, g1);
        ad${n} = f64x2.replace_lane(ad${n}, ${L}, stageAdd(g1, f64x2.extract_lane(dr${n}, ${L}), f64x2.extract_lane(sr${n}, ${L}), f64x2.extract_lane(rr${n}, ${L})));
        mu${n} = f64x2.replace_lane(mu${n}, ${L}, g1 == 1.0 ? f64x2.extract_lane(ar${n}, ${L}) : 0.0);
        li${n} = f64x2.replace_lane(li${n}, ${L}, stageLim(g1, f64x2.extract_lane(sl${n}, ${L})));
      }`;

const opV = (n, md) => `
    // ---- OP${n} (2 ボイス同時)
    {
      const g0${n} = sg${n};
      const e0 = en${n};
      const x = f64x2.sub(f64x2.add(e0, ad${n}), f64x2.mul(f64x2.add(e0, ONE), mu${n}));
      const done${n} = v128.bitselect(f64x2.le(x, li${n}), f64x2.ge(x, li${n}), f64x2.eq(g0${n}, ONE));
      const e1 = v128.bitselect(li${n}, x, done${n});
      const att = f64x2.add(f64x2.add(e1, tl${n}), am${n});
      en${n} = e1;
      if (v128.any_true(done${n})) {${lane(n, 0)}${lane(n, 1)}
      }
      const p = ph${n};
      const pm = f64x2.add(p, ${md});
      const tx = f64x2.mul(f64x2.sub(pm, f64x2.floor(pm)), K4096);
      const ti = i32x4.trunc_sat_f64x2_s_zero(tx);
      // 波形表の読み出し: 2 レーンぶんの隣り合う 2 値 (a, b) を読み、[a0 a1 b0 b1] に並べ替えて倍精度にする
      let ab = v128.load64_zero(TAB + ((tabA${n} + i32x4.extract_lane(ti, 0)) << 2));
      ab = v128.load64_lane(TAB + ((tabB${n} + i32x4.extract_lane(ti, 1)) << 2), ab, 1);
      const sh = v128.shuffle<i32>(ab, ab, 0, 2, 1, 3);
      const ta = f64x2.promote_low_f32x4(sh);
      const tb = f64x2.promote_low_f32x4(v128.shuffle<i32>(sh, sh, 2, 3, 0, 1));
      const wv = f64x2.add(ta, f64x2.mul(f64x2.sub(tb, ta), f64x2.sub(tx, f64x2.convert_low_i32x4_s(ti))));
      // 減衰 → 振幅の表引き (96 dB 以上は無音にするので、番号は 96 dB で頭打ちにして範囲外を読まない)
      const ix = i32x4.trunc_sat_f64x2_s_zero(f64x2.add(f64x2.mul(f64x2.min(att, K96), K64), HALF));
      const lin = f64x2(load<f64>(EXP + (i32x4.extract_lane(ix, 0) << 3)), load<f64>(EXP + (i32x4.extract_lane(ix, 1) << 3)));
      const off = v128.or(f64x2.eq(g0${n}, ZERO), f64x2.ge(att, K96));
      y${n} = v128.andnot(f64x2.mul(wv, lin), off);
      const pn = f64x2.add(p, inc${n});
      ph${n} = v128.bitselect(f64x2.sub(pn, ONE), pn, f64x2.ge(pn, ONE));
    }`;

const loadV = (n) => `
  const oa${n} = opAt(va, ${n - 1});
  const ob${n} = opAt(vb, ${n - 1});
  const inc${n} = f64x2(rd(oa${n} + 1) * pmA, rd(ob${n} + 1) * pmB);
  const ar${n} = f64x2(rd(oa${n} + 4), rd(ob${n} + 4));
  const dr${n} = f64x2(rd(oa${n} + 5), rd(ob${n} + 5));
  const sr${n} = f64x2(rd(oa${n} + 6), rd(ob${n} + 6));
  const rr${n} = f64x2(rd(oa${n} + 7), rd(ob${n} + 7));
  const sl${n} = f64x2(rd(oa${n} + 8), rd(ob${n} + 8));
  const tl${n} = f64x2(rd(oa${n} + 9), rd(ob${n} + 9));
  const am${n} = f64x2(rd(oa${n} + 10) * amA, rd(ob${n} + 10) * amB);
  const tabA${n} = <i32>rd(oa${n} + 11);
  const tabB${n} = <i32>rd(ob${n} + 11);
  const sgA${n} = rd(oa${n} + 3);
  const sgB${n} = rd(ob${n} + 3);
  let ph${n} = f64x2(rd(oa${n}), rd(ob${n}));
  let en${n} = f64x2(rd(oa${n} + 2), rd(ob${n} + 2));
  let sg${n} = f64x2(sgA${n}, sgB${n});
  let ad${n} = f64x2(stageAdd(sgA${n}, f64x2.extract_lane(dr${n}, 0), f64x2.extract_lane(sr${n}, 0), f64x2.extract_lane(rr${n}, 0)),
                     stageAdd(sgB${n}, f64x2.extract_lane(dr${n}, 1), f64x2.extract_lane(sr${n}, 1), f64x2.extract_lane(rr${n}, 1)));
  let mu${n} = f64x2(sgA${n} == 1.0 ? f64x2.extract_lane(ar${n}, 0) : 0.0, sgB${n} == 1.0 ? f64x2.extract_lane(ar${n}, 1) : 0.0);
  let li${n} = f64x2(stageLim(sgA${n}, f64x2.extract_lane(sl${n}, 0)), stageLim(sgB${n}, f64x2.extract_lane(sl${n}, 1)));
  let y${n}: v128 = f64x2.splat(0.0);`;

const saveV = (n) => `
  wr(oa${n}, f64x2.extract_lane(ph${n}, 0)); wr(ob${n}, f64x2.extract_lane(ph${n}, 1));
  wr(oa${n} + 2, f64x2.extract_lane(en${n}, 0)); wr(ob${n} + 2, f64x2.extract_lane(en${n}, 1));
  wr(oa${n} + 3, f64x2.extract_lane(sg${n}, 0)); wr(ob${n} + 3, f64x2.extract_lane(sg${n}, 1));`;

const simd = `
const ZERO: v128 = f64x2.splat(0.0);
const ONE: v128 = f64x2.splat(1.0);
const HALF: v128 = f64x2.splat(0.5);
const K64: v128 = f64x2.splat(64.0);
const K96: v128 = f64x2.splat(96.0);
const K4096: v128 = f64x2.splat(4096.0);

// 2 ボイス (va, vb) のサンプル s〜e-1 を出力に足す。ノイズ波形のオペレータは無い前提 (呼ぶ側が確認する)
// 演算は render と同じ順序・同じ精度 (f64) なので、結果も一致する。出力への足し込みも va → vb の順に 1 つずつ丸める
function render2(va: i32, vb: i32, s: i32, e: i32): void {
  const dt = <f64>(e - s) / SR;
  prep(va, dt);
  const pmA = PM;
  const amA = AMATT;
  prep(vb, dt);
  const pmB = PM;
  const amB = AMATT;
  const ba = va * VS;
  const bb = vb * VS;
${[1, 2, 3, 4].map(loadV).join('')}
  const ra = ROUT + ((<i32>rd(ba + 6) * 16) << 3);
  const rb = ROUT + ((<i32>rd(bb + 6) * 16) << 3);
  const fbs = f64x2(rd(ba + 7) * 0.5, rd(bb + 7) * 0.5);
  const gainA = rd(ba + 2) * 0.3;
  const gainB = rd(bb + 2) * 0.3;
  const gL = f64x2(rd(ba + 3) * gainA, rd(bb + 3) * gainB);
  const gR = f64x2(rd(ba + 4) * gainA, rd(bb + 4) * gainB);
  const two = 2.0;
  const m21 = f64x2(load<f64>(ra, 3 * 8) * two, load<f64>(rb, 3 * 8) * two);
  const m31 = f64x2(load<f64>(ra, 6 * 8) * two, load<f64>(rb, 6 * 8) * two);
  const m32 = f64x2(load<f64>(ra, 7 * 8) * two, load<f64>(rb, 7 * 8) * two);
  const m41 = f64x2(load<f64>(ra, 9 * 8) * two, load<f64>(rb, 9 * 8) * two);
  const m42 = f64x2(load<f64>(ra, 10 * 8) * two, load<f64>(rb, 10 * 8) * two);
  const m43 = f64x2(load<f64>(ra, 11 * 8) * two, load<f64>(rb, 11 * 8) * two);
  const w1 = f64x2(load<f64>(ra, 12 * 8), load<f64>(rb, 12 * 8));
  const w2 = f64x2(load<f64>(ra, 13 * 8), load<f64>(rb, 13 * 8));
  const w3 = f64x2(load<f64>(ra, 14 * 8), load<f64>(rb, 14 * 8));
  const w4 = f64x2(load<f64>(ra, 15 * 8), load<f64>(rb, 15 * 8));
  let fb1 = f64x2(rd(ba + 8), rd(bb + 8));
  let fb2 = f64x2(rd(ba + 9), rd(bb + 9));
  for (let i = s; i < e; i++) {
${opV(1, 'f64x2.mul(f64x2.add(fb1, fb2), fbs)')}
    const c1 = y1;
    fb2 = fb1;
    fb1 = c1;
${opV(2, 'f64x2.mul(m21, c1)')}
    const c2 = y2;
${opV(3, 'f64x2.add(f64x2.mul(m31, c1), f64x2.mul(m32, c2))')}
    const c3 = y3;
${opV(4, 'f64x2.add(f64x2.add(f64x2.mul(m41, c1), f64x2.mul(m42, c2)), f64x2.mul(m43, c3))')}
    const c4 = y4;
    const out = f64x2.add(f64x2.add(f64x2.add(f64x2.mul(w1, c1), f64x2.mul(w2, c2)), f64x2.mul(w3, c3)), f64x2.mul(w4, c4));
    const oL = f64x2.mul(out, gL);
    const oR = f64x2.mul(out, gR);
    const pl = OUTL + (i << 2);
    const pr = OUTR + (i << 2);
    let xl = <f32>(<f64>load<f32>(pl) + f64x2.extract_lane(oL, 0));
    xl = <f32>(<f64>xl + f64x2.extract_lane(oL, 1));
    store<f32>(pl, xl);
    let xr = <f32>(<f64>load<f32>(pr) + f64x2.extract_lane(oR, 0));
    xr = <f32>(<f64>xr + f64x2.extract_lane(oR, 1));
    store<f32>(pr, xr);
  }
${[1, 2, 3, 4].map(saveV).join('')}
  wr(ba + 8, f64x2.extract_lane(fb1, 0)); wr(bb + 8, f64x2.extract_lane(fb1, 1));
  wr(ba + 9, f64x2.extract_lane(fb2, 0)); wr(bb + 9, f64x2.extract_lane(fb2, 1));
  if (f64x2.extract_lane(sg1, 0) == 0.0 && f64x2.extract_lane(sg2, 0) == 0.0 && f64x2.extract_lane(sg3, 0) == 0.0 && f64x2.extract_lane(sg4, 0) == 0.0) wr(ba, 0.0);
  if (f64x2.extract_lane(sg1, 1) == 0.0 && f64x2.extract_lane(sg2, 1) == 0.0 && f64x2.extract_lane(sg3, 1) == 0.0 && f64x2.extract_lane(sg4, 1) == 0.0) wr(bb, 0.0);
}

// ノイズ波形のオペレータを持つボイスは SIMD にせず、1 ボイスずつ計算する (乱数を共有する順序があるため)
function hasNoise(v: i32): bool {
  return rd(opAt(v, 0) + 12) != 0.0 || rd(opAt(v, 1) + 12) != 0.0 || rd(opAt(v, 2) + 12) != 0.0 || rd(opAt(v, 3) + 12) != 0.0;
}

// renderScalar の SIMD 版。鳴っているボイスを番号順に 2 つずつ組にする (足し込みの順序は変わらない)
export function renderSimd(s: i32, e: i32): void {
  let pend = -1;
  for (let v = 0; v < ${NUM_VOICES}; v++) {
    if (rd(v * VS) == 0.0) continue;
    if (hasNoise(v)) {
      if (pend >= 0) { render(pend, s, e); pend = -1; }
      render(v, s, e);
    } else if (pend < 0) {
      pend = v;
    } else {
      render2(pend, v, s, e);
      pend = -1;
    }
  }
  if (pend >= 0) render(pend, s, e);
}

export function processBlockSimd(n: i32): void {
  clearOut(n);
  renderSimd(0, n);
}
`;

const build = (withSimd) => `// 自動生成 (gen.mjs)。直接は編集しない。
// 状態の配置は src/Synth/Engine.purs の「状態の配置」と同じ (ボイス 1 つ = 84 個の f64、オペレータ 1 つ = 16 個)。

export const ST: i32 = 65536;                       // f64[264 * 84]  全ボイスの状態
export const EXP: i32 = ST + ${NUM_VOICES} * ${VOICE_STRIDE} * 8;          // f64[${EXP_N}]      減衰 (dB) → 振幅の表
export const ROUT: i32 = EXP + ${EXP_N} * 8;            // f64[${ROUT_N}]       アルゴリズムの係数
export const TAB: i32 = ROUT + ${ROUT_N} * 8;             // f32[${TAB_N}]  波形表
export const OUTL: i32 = (TAB + ${TAB_N} * 4 + 15) & ~15; // f32[${OUT_CAP}]  出力の左 (最大 ${OUT_CAP} サンプル)
export const OUTR: i32 = OUTL + ${OUT_CAP * 4};                    // f32[${OUT_CAP}]  出力の右
export const SEED: i32 = OUTR + ${OUT_CAP * 4};                // i32            ノイズの乱数 (xorshift32)

const VS: i32 = ${VOICE_STRIDE};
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

// 出力バッファの先頭 n サンプルを 0 に戻す (ブロックの始めに呼ぶ)
export function clearOut(n: i32): void {
  memory.fill(OUTL, 0, n << 2);
  memory.fill(OUTR, 0, n << 2);
}

// 区間 [s, e) を描いて出力に足す。鳴っているボイスだけ計算する (Engine.purs の process の内側のループ)。
// 発音・消音の予約の時刻でブロックを区切るため、1 ブロックのうちに区間を変えて何回も呼ばれる
export function renderScalar(s: i32, e: i32): void {
  for (let v = 0; v < ${NUM_VOICES}; v++) {
    if (rd(v * VS) != 0.0) render(v, s, e);
  }
}

export function processBlock(n: i32): void {
  clearOut(n);
  renderScalar(0, n);
}

${withSimd ? simd : ''}
export function activeVoices(): i32 {
  let c = 0;
  for (let v = 0; v < ${NUM_VOICES}; v++) if (rd(v * VS) != 0.0) c++;
  return c;
}
`;
// SIMD 付き (engine.ts) と、SIMD なし (engine-scalar.ts。SIMD に対応していない古いブラウザ用) の 2 つを作る
for (const [name, withSimd] of [['engine.ts', true], ['engine-scalar.ts', false]]) {
  const src = build(withSimd);
  writeFileSync(new URL('./assembly/' + name, import.meta.url), src);
  console.log('generated', name, src.length, 'bytes');
}
