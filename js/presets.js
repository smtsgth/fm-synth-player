/*
 * presets.js — プリセット音色バンク
 *
 *   @0〜@127   メロディ楽器 128 音色 (GM の並び順に準拠した 16 系統 × 8 音色)
 *   @128〜@159 拡張音色 32 音色 (FM らしい音・チップチューンなど 4 系統 × 8 音色。gm は MIDI 書き出し時の楽器番号)
 *   @160〜@177 ドラムキット 18 音色 (MML のリズムトラック R で B S H O C Y T M L P W K F G U N X Q として使う)
 *
 * 各オペレータ: AR(0-31) DR(0-31) SR(0-31) RR(0-15) SL(0-15) TL(0-127) KS(0-3) MUL(0-15) DT(-7〜7) AM WAVE
 *   MUL 0 は 0.5 倍。TL は 1 段 0.75 dB の減衰。
 *   WAVE: 0 サイン / 1 ハーフサイン / 2 絶対値サイン / 3 矩形 / 4 ノコギリ / 5 ノイズ
 * ドラム音色は note (発音する音程) と pan (定位) を持つ。
 */
const WAVE_NAMES = ['サイン', 'ハーフサイン', '絶対値サイン', '矩形', 'ノコギリ', 'ノイズ'];
const DRUM_KEYS = 'BSHOCYTMLPWKFGUNXQ';
const EXT_FIRST = 128;
const DRUM_FIRST = 160;
const PATCH_FAMILIES = [
  'ピアノ', 'クロマチック・パーカッション', 'オルガン', 'ギター', 'ベース', 'ストリングス', 'アンサンブル', 'ブラス',
  'リード', 'パイプ', 'シンセリード', 'シンセパッド', 'シンセ効果', '民族楽器', 'パーカッシブ', '効果音',
  '拡張: FM キー・ベル', '拡張: FM ベース・リード', '拡張: チップチューン', '拡張: パッド・効果',
];

const PRESET_BANK = (() => {
  const NOISE = 5, SQUARE = 3, SAW = 4, HALF = 1, ABS = 2;
  const o = (ar, dr, sr, rr, sl, tl, ks, mul, dt = 0, wave = 0, am = 0) => ({ ar, dr, sr, rr, sl, tl, ks, mul, dt, am: !!am, wave });
  const OFF = () => o(31, 0, 0, 15, 0, 127, 0, 1);
  const P = (name, alg, fb, ops, lfo = [5, 0, 0], pitch = [0, 0.05]) => ({
    name, alg, fb, lfo: { freq: lfo[0], pmd: lfo[1], amd: lfo[2] }, pitch: { start: pitch[0], time: pitch[1] }, ops,
  });
  const up = (a, b) => Math.min(31, a + b);

  // ---- 系統ごとの音色ジェネレータ (パラメータで明るさ・減衰などを変える)
  function keys(n, p = {}) {
    const b = p.bright ?? 30, mdr = p.mdr ?? 8, dr = p.dr ?? 5, ks = p.ks ?? 2, sl = p.sl ?? 3, sr = p.sr ?? 2, rr = p.rr ?? 7;
    return P(n, 4, p.fb ?? 3, [
      o(31, mdr, 2, rr, 4, b, ks, p.mul ?? 1, 0, p.mwave ?? 0),
      o(31, dr, sr, rr, sl, 0, ks, 1),
      o(31, up(mdr, 1), 2, rr, 4, p.bright2 ?? b + 6, ks, p.mul2 ?? 1),
      o(31, dr, sr, rr, sl, 2, ks, p.cmul2 ?? 1, p.dt ?? 1),
    ], p.lfo);
  }
  function mallet(n, p = {}) {
    const b = p.bright ?? 28, dr = p.dr ?? 7, mdr = p.mdr ?? up(dr, 3), mul = p.mul ?? 4, cmul = p.cmul ?? 1, rr = p.rr ?? 6;
    return P(n, 4, p.fb ?? 0, [
      o(31, mdr, mdr, 6, 15, b, 2, mul, p.dt ?? 0),
      o(31, dr, dr, rr, 15, 0, 2, cmul, 0, 0, p.am ? 1 : 0),
      o(31, up(mdr, 2), up(mdr, 2), 6, 15, b + 10, 2, p.mul2 ?? Math.min(15, mul * 2 + 1)),
      o(31, dr, dr, rr, 15, p.tl2 ?? 10, 2, p.cmul2 ?? cmul, 2, 0, p.am ? 1 : 0),
    ], p.lfo);
  }
  function organ(n, p = {}) {
    const m = p.muls ?? [0, 1, 2, 4], t = p.tls ?? [14, 6, 10, 16], rr = p.rr ?? 9;
    const ops = m.map((mul, i) => o(p.ar ?? 31, 0, 0, rr, 0, t[i], 0, mul, i === 3 ? (p.dt ?? 0) : 0, p.wave ?? 0, p.am ? 1 : 0));
    if (p.perc) ops[3] = o(31, 10, 10, rr, 15, p.perc, 0, p.percMul ?? 3);
    return P(n, 7, p.fb ?? 0, ops, p.lfo ?? [6.5, p.vib ?? 4, p.amd ?? 0]);
  }
  function pluck(n, p = {}) {
    const b = p.bright ?? 26, mdr = p.mdr ?? 12, dr = p.dr ?? 7, sr = p.sr ?? 4, rr = p.rr ?? 8, sl = p.sl ?? 8;
    return P(n, 4, p.fb ?? 4, [
      o(31, mdr, 4, rr, 6, b, 2, p.mul ?? 1),
      o(31, dr, sr, rr, sl, 0, 2, 1),
      o(31, up(mdr, 2), 6, rr, 8, p.bright2 ?? b + 8, 2, p.mul2 ?? 3),
      o(31, up(dr, 1), sr, rr, sl, 6, 2, p.cmul2 ?? 1, p.dt ?? 2),
    ], p.lfo);
  }
  function bass(n, p = {}) {
    const b = p.bright ?? 26, mdr = p.mdr ?? 11, dr = p.dr ?? 5, sr = p.sr ?? 2, rr = p.rr ?? 10;
    return P(n, 4, p.fb ?? 5, [
      o(31, mdr, 4, rr, p.msl ?? 5, b, 1, p.mul ?? 1, 0, p.mwave ?? 0),
      o(31, dr, sr, rr, 1, 0, 1, p.cmul ?? 1, 0, p.wave ?? 0),
      o(31, p.mdr2 ?? 14, 6, rr, 8, p.bright2 ?? 38, 1, p.mul2 ?? 3),
      o(31, dr, sr, rr, 1, 6, 1, p.cmul ?? 1, 1, p.wave ?? 0),
    ], p.lfo);
  }
  function bowed(n, p = {}) {
    const ar = p.ar ?? 11, b = p.bright ?? 30, rr = p.rr ?? 6, dt = p.dt ?? 1, am = p.am ? 1 : 0;
    return P(n, 4, p.fb ?? 2, [
      o(up(ar, 1), 2, 0, rr, 1, b, 0, p.mul ?? 1, 0, p.mwave ?? 0),
      o(ar, p.dr ?? 2, p.sr ?? 0, rr, p.sl ?? 1, 4, 0, p.cmul ?? 1, dt, p.wave ?? 0, am),
      o(up(ar, 1), 2, 0, rr, 1, p.bright2 ?? b + 2, 0, p.mul2 ?? 1),
      o(ar, p.dr ?? 2, p.sr ?? 0, rr, p.sl ?? 1, 4, 0, p.cmul2 ?? p.cmul ?? 1, -dt - 1, p.wave ?? 0, am),
    ], p.lfo ?? [5.5, p.vib ?? 7, p.amd ?? 0]);
  }
  const pad = (n, p = {}) => bowed(n, { ar: 8, rr: 4, ...p });
  function brass(n, p = {}) {
    const ar = p.ar ?? 16, b = p.bright ?? 24, dr = p.dr ?? 4, sl = p.sl ?? 1, sr = p.sr ?? 0, rr = p.rr ?? 8, dt = p.dt ?? 2;
    return P(n, 4, p.fb ?? 5, [
      o(Math.max(1, ar - 2), 6, sr, rr, 2, b, 1, p.mul ?? 1),
      o(ar, dr, sr, rr, sl, 0, 1, 1),
      o(Math.max(1, ar - 3), 6, sr, rr, 2, b + 2, 1, p.mul ?? 1, dt),
      o(ar, dr, sr, rr, sl, 2, 1, 1, -dt),
    ], p.lfo ?? [5.5, p.vib ?? 6, 0]);
  }
  function reed(n, p = {}) {
    const ar = p.ar ?? 17, b = p.bright ?? 28, rr = p.rr ?? 8;
    return P(n, 4, p.fb ?? 3, [
      o(ar, 3, 0, rr, 1, b, 1, p.mul ?? 2),
      o(ar, 2, 0, rr, 1, 0, 1, 1),
      o(ar, 3, 0, rr, 1, p.bright2 ?? b + 6, 1, p.mul2 ?? 1),
      o(ar, 2, 0, rr, 1, p.tl2 ?? 10, 1, p.cmul2 ?? 2, p.dt ?? 0),
    ], p.lfo ?? [5, p.vib ?? 5, 0]);
  }
  function pipe(n, p = {}) {
    const ar = p.ar ?? 13, mul = p.mul ?? 1, rr = p.rr ?? 7;
    return P(n, 6, p.fb ?? 4, [
      o(ar, 2, 0, rr, 1, p.bright ?? 40, 0, mul),
      o(Math.max(1, ar - 1), 1, 0, rr, 1, 2, 0, mul, 0, 0, 1),
      o(ar, 1, 0, rr, 1, p.h2 ?? 26, 0, Math.min(15, mul * 2)),
      o(ar, p.bdr ?? 4, 0, rr, 2, p.breath ?? 52, 0, 8, 0, NOISE),
    ], p.lfo ?? [5, p.vib ?? 6, 1]);
  }
  function lead(n, p = {}) {
    const b = p.bright ?? 20, ar = p.ar ?? 31, rr = p.rr ?? 8, am = p.am ? 1 : 0;
    return P(n, 4, p.fb ?? 6, [
      o(31, 2, 0, 8, 1, b, 1, p.mul ?? 1, 0, p.mwave ?? 0),
      o(ar, p.dr ?? 2, 0, rr, 1, 0, 1, p.cmul ?? 1, 0, p.wave ?? 0, am),
      o(31, 3, 0, 8, 1, p.bright2 ?? 36, 1, p.mul2 ?? 2),
      o(ar, p.dr ?? 2, 0, rr, 1, p.tl2 ?? 4, 1, p.cmul2 ?? 1, p.dt ?? 3, p.wave2 ?? p.wave ?? 0, am),
    ], p.lfo ?? [5.8, p.vib ?? 10, p.amd ?? 0], p.pitch);
  }
  function voice(n, p = {}) {
    const ar = p.ar ?? 10, rr = p.rr ?? 6;
    return P(n, 5, p.fb ?? 1, [
      o(ar, 2, 0, 6, 1, p.bright ?? 38, 0, 1),
      o(ar, 2, 0, rr, 1, 4, 0, 1, 1, 0, 1),
      o(ar, 2, 0, rr, 1, p.f2 ?? 14, 0, p.mul2 ?? 3, -1),
      o(ar, 2, 0, rr, 1, p.f3 ?? 20, 0, p.mul3 ?? 4, 2),
    ], p.lfo ?? [5.2, p.vib ?? 8, 1]);
  }
  function perc(n, p = {}) {
    const dr = p.dr ?? 10, ndr = p.ndr ?? 14, rr = p.rr ?? 9;
    return P(n, 6, p.fb ?? 0, [
      o(31, dr, dr, rr, 15, p.mod ?? 30, 0, p.mul ?? 1),
      o(31, dr, dr, rr, 15, p.tl ?? 0, 0, p.cmul ?? 1, 0, p.wave ?? 0),
      o(31, ndr, ndr, 10, 15, p.noise ?? 127, 0, 15, 0, NOISE),
      OFF(),
    ], [5, 0, 0], [p.ps ?? 0, p.pt ?? 0.05]);
  }
  function nfx(n, p = {}) {
    const ar = p.ar ?? 31, dr = p.dr ?? 0, sr = p.sr ?? 0, rr = p.rr ?? 8, sl = p.sl ?? 0;
    return P(n, 4, 0, [
      OFF(), OFF(),
      o(ar, dr, sr, rr, sl, p.mod ?? 8, 0, 15, 0, NOISE),
      o(ar, dr, sr, rr, sl, 0, 0, p.mul ?? 4, 0, p.wave ?? 0, p.am ? 1 : 0),
    ], p.lfo ?? [5, 0, 0], p.pitch);
  }

  const melodic = [
    // ピアノ
    keys('Grand Piano', { bright: 28, mdr: 9, fb: 2 }),
    keys('Bright Piano', { bright: 22, mdr: 8, fb: 3 }),
    keys('Electric Grand', { bright: 24, fb: 4, dt: 2, mul2: 2 }),
    keys('Honky-tonk', { bright: 26, dt: 7 }),
    keys('E.Piano 1', { bright: 40, mul: 14, mdr: 10, bright2: 32, ks: 2 }),
    keys('E.Piano 2', { bright: 30, mul: 1, mul2: 8, bright2: 38, fb: 2, dr: 4 }),
    pluck('Harpsichord', { bright: 18, mul: 3, dr: 7, fb: 5, mul2: 5 }),
    pluck('Clavinet', { bright: 16, mul: 1, mdr: 9, dr: 9, fb: 6, mul2: 2 }),
    // クロマチック・パーカッション
    mallet('Celesta', { mul: 4, cmul: 2, bright: 32, dr: 6 }),
    mallet('Glockenspiel', { mul: 7, cmul: 4, bright: 30, dr: 6 }),
    mallet('Music Box', { mul: 5, cmul: 2, bright: 30, dr: 7 }),
    mallet('Vibraphone', { mul: 4, bright: 34, dr: 4, am: true, lfo: [5.5, 0, 4] }),
    mallet('Marimba', { mul: 4, bright: 30, dr: 9, mdr: 14 }),
    mallet('Xylophone', { mul: 3, bright: 26, dr: 11, cmul: 2 }),
    mallet('Tubular Bells', { mul: 7, cmul: 2, bright: 24, dr: 4 }),
    pluck('Dulcimer', { bright: 22, mul: 3, dr: 6, dt: 3 }),
    // オルガン
    organ('Drawbar Organ', { muls: [0, 1, 2, 4], tls: [14, 6, 10, 16] }),
    organ('Percussive Organ', { muls: [0, 1, 2, 3], tls: [16, 6, 12, 0], perc: 6, percMul: 3 }),
    organ('Rock Organ', { muls: [0, 1, 2, 3], tls: [10, 4, 6, 12], fb: 3, vib: 8 }),
    organ('Church Organ', { muls: [0, 1, 2, 4], tls: [6, 4, 8, 10], rr: 6, fb: 1, ar: 22 }),
    reed('Reed Organ', { ar: 20, bright: 34, vib: 2 }),
    reed('Accordion', { ar: 20, bright: 26, vib: 6, fb: 4, dt: 4 }),
    reed('Harmonica', { ar: 18, bright: 24, vib: 10, mul: 1 }),
    reed('Tango Accordion', { ar: 21, bright: 28, fb: 4, dt: -4 }),
    // ギター
    pluck('Nylon Guitar', { bright: 32, dr: 6, fb: 2 }),
    pluck('Steel Guitar', { bright: 24, dr: 6, mul2: 4, fb: 3 }),
    pluck('Jazz Guitar', { bright: 36, dr: 6, fb: 1 }),
    pluck('Clean Guitar', { bright: 26, dr: 5, sr: 2, sl: 5, fb: 4 }),
    pluck('Muted Guitar', { bright: 28, dr: 12, sr: 10, rr: 12, sl: 15 }),
    lead('Overdrive Guitar', { bright: 12, fb: 7, bright2: 24, vib: 4 }),
    lead('Distortion Guitar', { bright: 8, fb: 7, bright2: 18, wave: SQUARE, vib: 4 }),
    mallet('Guitar Harmonics', { mul: 2, cmul: 2, bright: 40, dr: 5 }),
    // ベース
    bass('Acoustic Bass', { bright: 34, dr: 6, fb: 2 }),
    bass('Finger Bass', { bright: 28, dr: 5 }),
    bass('Pick Bass', { bright: 22, mdr: 13 }),
    bass('Fretless Bass', { bright: 32, mdr: 4, dr: 3, fb: 2, msl: 2 }),
    bass('Slap Bass 1', { bright: 18, mdr: 15, fb: 6, mul2: 5, bright2: 28 }),
    bass('Slap Bass 2', { bright: 16, mdr: 16, fb: 7, mul2: 7, bright2: 30 }),
    bass('Synth Bass 1', { bright: 26, fb: 6, mul2: 3 }),
    bass('Synth Bass 2', { bright: 20, fb: 7, mdr: 9, wave: SAW, bright2: 44 }),
    // ストリングス
    bowed('Violin', { ar: 14, bright: 26, vib: 12, fb: 3 }),
    bowed('Viola', { ar: 13, bright: 28, vib: 10 }),
    bowed('Cello', { ar: 13, bright: 30, vib: 10 }),
    bowed('Contrabass', { ar: 12, bright: 30, vib: 6 }),
    bowed('Tremolo Strings', { ar: 12, bright: 28, am: true, lfo: [8, 0, 8] }),
    pluck('Pizzicato', { bright: 34, dr: 10, sl: 15, sr: 8, rr: 9, fb: 1 }),
    pluck('Harp', { bright: 36, dr: 5, mul2: 2, fb: 1 }),
    perc('Timpani', { ps: 2, pt: 0.2, dr: 7, mod: 36, noise: 60, ndr: 16 }),
    // アンサンブル
    bowed('Strings', { ar: 11, bright: 30 }),
    bowed('Slow Strings', { ar: 8, bright: 32 }),
    bowed('Synth Strings 1', { ar: 12, bright: 24, fb: 5, dt: 2 }),
    bowed('Synth Strings 2', { ar: 10, bright: 20, fb: 6, dt: 3, wave: SAW, bright2: 60 }),
    voice('Choir Aahs', { ar: 10, mul2: 3 }),
    voice('Voice Oohs', { ar: 10, bright: 44, mul2: 2, f2: 18, f3: 30 }),
    voice('Synth Voice', { ar: 12, bright: 34, mul2: 4, mul3: 6 }),
    brass('Orchestra Hit', { ar: 31, bright: 14, dr: 10, sl: 15, sr: 8, rr: 8, dt: 4 }),
    // ブラス
    brass('Trumpet', { ar: 17, bright: 22, vib: 8 }),
    brass('Trombone', { ar: 15, bright: 26 }),
    brass('Tuba', { ar: 14, bright: 30, fb: 3 }),
    brass('Muted Trumpet', { ar: 17, bright: 30, mul: 3, fb: 4 }),
    brass('French Horn', { ar: 13, bright: 34, fb: 2 }),
    brass('Brass Section', { ar: 16, bright: 22, dt: 5 }),
    brass('Synth Brass 1', { ar: 20, bright: 18, fb: 6 }),
    brass('Synth Brass 2', { ar: 14, bright: 22, fb: 5, vib: 4, dt: 4 }),
    // リード
    reed('Soprano Sax', { bright: 22, mul: 1, vib: 8, fb: 5 }),
    reed('Alto Sax', { bright: 20, mul: 1, fb: 5, vib: 7 }),
    reed('Tenor Sax', { bright: 20, mul: 1, fb: 6 }),
    reed('Baritone Sax', { bright: 22, mul: 1, fb: 6, vib: 3 }),
    reed('Oboe', { bright: 22, mul: 3, fb: 2 }),
    reed('English Horn', { bright: 26, mul: 3, vib: 4 }),
    reed('Bassoon', { bright: 24, mul: 2, fb: 3, vib: 3 }),
    reed('Clarinet', { bright: 28, mul: 2, fb: 0 }),
    // パイプ
    pipe('Piccolo', { breath: 50, h2: 34, vib: 7 }),
    pipe('Flute', {}),
    pipe('Recorder', { breath: 60, h2: 24, vib: 0 }),
    pipe('Pan Flute', { breath: 40, ar: 12 }),
    pipe('Blown Bottle', { breath: 36, h2: 50, bright: 50 }),
    pipe('Shakuhachi', { breath: 34, bright: 36, vib: 10 }),
    pipe('Whistle', { breath: 60, h2: 60, bright: 60, vib: 6 }),
    pipe('Ocarina', { breath: 60, h2: 40, bright: 56 }),
    // シンセリード
    lead('Square Lead', { wave: SQUARE, bright: 127, bright2: 127, fb: 0, dt: 2, vib: 8 }),
    lead('Saw Lead', { wave: SAW, bright: 127, bright2: 127, fb: 0, dt: 3, vib: 8 }),
    pipe('Calliope', { breath: 44, h2: 20, bright: 30 }),
    pipe('Chiff Lead', { breath: 30, ar: 20, bdr: 12, h2: 22 }),
    lead('Charang', { fb: 7, bright: 10, bright2: 30 }),
    voice('Voice Lead', { ar: 16, bright: 30, vib: 10 }),
    lead('Fifths Lead', { wave: SAW, bright: 127, bright2: 127, fb: 0, cmul: 2, cmul2: 3, dt: 0 }),
    lead('Bass + Lead', { wave: SAW, bright: 127, bright2: 127, fb: 0, cmul2: 0, dt: 0 }),
    // シンセパッド
    pad('New Age Pad', { bright: 30, mul2: 3, bright2: 40 }),
    pad('Warm Pad', { bright: 36 }),
    pad('Polysynth', { ar: 16, bright: 22, wave: SAW, bright2: 60, rr: 6 }),
    voice('Choir Pad', { ar: 8, rr: 4 }),
    pad('Bowed Pad', { ar: 9, bright: 28, vib: 4 }),
    pad('Metallic Pad', { mul: 7, bright: 30, mul2: 5 }),
    pad('Halo Pad', { ar: 7, mul2: 2, bright2: 34, vib: 5 }),
    pad('Sweep Pad', { ar: 6, bright: 20, wave: SAW, lfo: [0.3, 12, 0] }),
    // シンセ効果
    mallet('Rain', { mul: 9, bright: 28, dr: 9, dt: 3 }),
    pad('Soundtrack', { ar: 6, mul: 5, bright: 34 }),
    mallet('Crystal', { mul: 9, cmul: 4, bright: 28, dr: 4 }),
    pluck('Atmosphere', { bright: 30, dr: 3, sl: 6, sr: 1, rr: 5 }),
    pad('Brightness', { ar: 12, bright: 16, mul: 4 }),
    pad('Goblins', { ar: 5, mul: 7, fb: 7, lfo: [0.8, 30, 0] }),
    pad('Echoes', { ar: 14, bright: 26, am: true, lfo: [3, 0, 10] }),
    lead('Sci-Fi', { mul2: 9, bright2: 24, lfo: [3, 40, 0] }),
    // 民族楽器
    pluck('Sitar', { bright: 14, mul: 2, fb: 6, dr: 4, sr: 2 }),
    pluck('Banjo', { bright: 20, dr: 9, mul2: 5 }),
    pluck('Shamisen', { bright: 16, dr: 10, mul: 3, fb: 5 }),
    pluck('Koto', { bright: 24, dr: 6, mul: 2 }),
    mallet('Kalimba', { mul: 3, bright: 32, dr: 8 }),
    reed('Bagpipe', { ar: 20, bright: 16, mul: 3, fb: 6, vib: 0 }),
    bowed('Fiddle', { ar: 15, bright: 22, vib: 14, fb: 4 }),
    reed('Shanai', { bright: 16, mul: 3, vib: 12, fb: 5 }),
    // パーカッシブ
    mallet('Tinkle Bell', { mul: 9, cmul: 3, bright: 24, dr: 6 }),
    mallet('Agogo', { mul: 3, cmul: 2, bright: 26, dr: 10 }),
    mallet('Steel Drums', { mul: 3, bright: 24, dr: 7, mul2: 5 }),
    perc('Woodblock', { dr: 16, mod: 24, mul: 3, cmul: 2 }),
    perc('Taiko Drum', { ps: 5, pt: 0.06, dr: 10, noise: 30, ndr: 12 }),
    perc('Melodic Tom', { ps: 7, pt: 0.1, dr: 10, noise: 50 }),
    perc('Synth Drum', { ps: 12, pt: 0.15, dr: 9, mod: 127 }),
    nfx('Reverse Cymbal', { ar: 6, rr: 12, mul: 12 }),
    // 効果音
    nfx('Fret Noise', { dr: 16, sl: 15, sr: 16, mul: 3, mod: 16 }),
    nfx('Breath Noise', { ar: 14, dr: 6, sl: 6, mul: 4, mod: 6 }),
    nfx('Seashore', { ar: 4, dr: 1, sl: 2, mul: 2, am: true, lfo: [0.2, 0, 14] }),
    pipe('Bird Tweet', { breath: 80, h2: 60, bright: 70, lfo: [14, 100, 0] }),
    lead('Telephone Ring', { wave: SQUARE, bright: 127, bright2: 127, fb: 0, am: true, lfo: [16, 0, 24] }),
    nfx('Helicopter', { ar: 20, mul: 1, am: true, lfo: [12, 0, 20] }),
    nfx('Applause', { ar: 10, dr: 2, sl: 4, mul: 9, mod: 0, am: true, lfo: [7, 0, 8] }),
    perc('Gunshot', { noise: 0, ndr: 9, dr: 14, mod: 127, tl: 127 }),
  ];

  // ---- 拡張音色 (@128〜@159)。gm は MIDI に書き出すときの楽器番号
  function chip(n, p = {}) {
    // 1 オペレータだけ鳴らすファミコン風の単純な波形
    const ar = p.ar ?? 31, dr = p.dr ?? 0, sl = p.sl ?? 0, sr = p.sr ?? 0, rr = p.rr ?? 10;
    const ops = [OFF(), OFF(), OFF(), o(ar, dr, sr, rr, sl, p.tl ?? 2, 0, p.mul ?? 1, 0, p.wave ?? SQUARE)];
    if (p.mod != null) ops[2] = o(31, p.mdr ?? 0, 0, rr, p.msl ?? 0, p.mod, 0, p.mmul ?? 1, 0, p.mwave ?? 0);
    return P(n, p.mod != null ? 4 : 7, 0, ops, p.lfo ?? [6, p.vib ?? 0, 0], p.pitch);
  }
  const gm = (patch, prog) => Object.assign(patch, { gm: prog });
  const ext = [
    // FM キー・ベル
    gm(keys('DX E.Piano', { bright: 44, mul: 14, mdr: 12, bright2: 26, mul2: 1, fb: 0, dr: 4, ks: 2 }), 4),
    gm(keys('Tine Piano', { bright: 34, mul: 15, mdr: 14, bright2: 30, fb: 1, dr: 5, dt: 2 }), 4),
    gm(keys('FM Grand', { bright: 24, mul: 1, mdr: 7, bright2: 40, mul2: 7, fb: 3, dr: 5 }), 0),
    gm(mallet('FM Bell', { mul: 3, cmul: 1, bright: 22, dr: 4, mul2: 9, dt: 3 }), 14),
    gm(mallet('Glass Harp', { mul: 2, cmul: 2, bright: 36, dr: 3, mul2: 5 }), 98),
    gm(mallet('Toy Piano', { mul: 7, cmul: 1, bright: 26, dr: 8, mul2: 13 }), 8),
    gm(mallet('Wood Mallet', { mul: 5, cmul: 1, bright: 30, dr: 12, mdr: 18 }), 12),
    gm(keys('Digital Clav', { bright: 14, mul: 3, mdr: 8, bright2: 20, mul2: 5, fb: 6, dr: 8, sl: 8 }), 7),
    // FM ベース・リード
    gm(bass('FM Bass', { bright: 14, fb: 7, mdr: 10, mul2: 1, bright2: 30 }), 38),
    gm(bass('Wood Bass FM', { bright: 30, fb: 3, mdr: 13, dr: 8, sr: 4, mul2: 4 }), 32),
    gm(bass('Rubber Bass', { bright: 22, fb: 4, mdr: 6, mul: 0, bright2: 46 }), 39),
    gm(lead('Sync Lead', { bright: 10, fb: 5, mul2: 5, bright2: 22, vib: 6 }), 81),
    gm(lead('Hollow Lead', { bright: 30, fb: 2, mul: 2, cmul: 1, bright2: 40, vib: 8 }), 80),
    gm(brass('Brass Lead', { ar: 22, bright: 18, fb: 6, vib: 6 }), 62),
    gm(lead('Whistle Lead', { bright: 60, fb: 0, bright2: 70, vib: 12, ar: 20 }), 78),
    gm(lead('Solo Synth', { wave: SAW, bright: 34, bright2: 60, fb: 3, dt: 4, vib: 9 }), 81),
    // チップチューン
    gm(chip('Chip Square', { vib: 0 }), 80),
    gm(chip('Chip Pulse', { mod: 30, mmul: 2, wave: SQUARE }), 80),
    gm(chip('Chip Triangle', { wave: ABS, tl: 0 }), 80),
    gm(chip('Chip Saw', { wave: SAW, tl: 0 }), 81),
    gm(chip('Chip Bass', { wave: SQUARE, dr: 6, sl: 3, tl: 0, mod: 40, mmul: 1, mwave: SQUARE }), 38),
    gm(chip('Chip Vibrato', { vib: 25, lfo: [6, 25, 0] }), 80),
    gm(chip('Chip Blip', { dr: 14, sr: 14, sl: 15, rr: 12, pitch: [12, 0.02] }), 80),
    gm(chip('Chip Noise', { wave: NOISE, mul: 10, dr: 10, sr: 10, sl: 15, tl: 6 }), 127),
    // パッド・効果
    gm(pad('Glass Pad', { ar: 7, mul: 3, bright: 34, mul2: 7, bright2: 44 }), 92),
    gm(pad('Dark Pad', { ar: 6, bright: 40, rr: 3, vib: 3 }), 89),
    gm(bowed('Bright Strings', { ar: 15, bright: 20, fb: 5, dt: 3, wave: SAW, bright2: 64 }), 50),
    gm(brass('Analog Brass', { ar: 12, bright: 16, fb: 6, dt: 5, vib: 3 }), 62),
    gm(voice('Space Choir', { ar: 7, rr: 3, bright: 40, mul2: 5, vib: 6 }), 91),
    gm(lead('Laser', { wave: SQUARE, bright: 127, bright2: 127, fb: 0, pitch: [36, 0.12], vib: 0 }), 127),
    gm(nfx('Wind', { ar: 10, rr: 6, mul: 6, mod: 2, am: true, lfo: [0.4, 0, 12] }), 122),
    gm(mallet('Water Drop', { mul: 1, cmul: 1, bright: 20, dr: 10 }), 96),
  ];
  // mallet() は pitch を取らないので、Water Drop だけ後から設定する
  ext[31].pitch = { start: 12, time: 0.03 };

  // ---- ドラムキット (順番は DRUM_KEYS = B S H O C Y T M L P W K F G U N X Q と対応)
  const drum = (name, note, pan, patch) => Object.assign(patch, { name, note, pan });
  const hat = (cdr, crr) => P('', 4, 0, [OFF(), OFF(), o(31, 0, 0, crr, 0, 4, 0, 15, 0, NOISE), o(31, cdr, cdr, crr, 15, 6, 0, 13)]);
  const tom = () => P('', 6, 0, [
    o(31, 14, 14, 10, 15, 44, 0, 1), o(31, 11, 10, 10, 15, 0, 0, 1),
    o(31, 18, 18, 12, 15, 30, 0, 15, 0, NOISE), OFF(),
  ], [5, 0, 0], [7, 0.08]);
  const drums = [
    drum('Bass Drum', 36, 64, P('', 6, 0, [
      o(31, 16, 16, 10, 15, 36, 0, 1), o(31, 11, 11, 10, 15, 0, 0, 1),
      o(31, 24, 24, 15, 15, 24, 0, 15, 0, NOISE), OFF(),
    ], [5, 0, 0], [24, 0.025])),
    drum('Snare Drum', 55, 64, P('', 6, 0, [
      o(31, 16, 16, 12, 15, 40, 0, 1), o(31, 15, 15, 12, 15, 6, 0, 1),
      o(31, 13, 13, 12, 15, 2, 0, 15, 0, NOISE), OFF(),
    ], [5, 0, 0], [7, 0.02])),
    drum('Closed Hi-Hat', 84, 80, hat(22, 15)),
    drum('Open Hi-Hat', 84, 80, hat(10, 9)),
    drum('Crash Cymbal', 80, 44, P('', 4, 0, [
      o(31, 0, 0, 7, 0, 6, 0, 15, 0, NOISE), o(31, 7, 7, 6, 15, 4, 0, 9),
      o(31, 0, 0, 7, 0, 2, 0, 15, 0, NOISE), o(31, 6, 6, 6, 15, 8, 0, 5),
    ])),
    drum('Ride Cymbal', 80, 88, P('', 4, 0, [
      o(31, 6, 6, 7, 15, 26, 0, 7), o(31, 7, 6, 7, 15, 10, 0, 3),
      o(31, 0, 0, 7, 0, 8, 0, 15, 0, NOISE), o(31, 8, 7, 7, 15, 16, 0, 13),
    ])),
    drum('High Tom', 57, 52, tom()),
    drum('Mid Tom', 52, 64, tom()),
    drum('Low Tom', 45, 76, tom()),
    drum('Hand Clap', 64, 60, P('', 4, 0, [OFF(), OFF(), o(31, 0, 0, 12, 0, 0, 0, 15, 0, NOISE), o(31, 14, 14, 12, 15, 0, 0, 3)])),
    drum('Rim Shot', 72, 70, P('', 6, 0, [
      o(31, 20, 20, 14, 15, 30, 0, 3), o(31, 20, 20, 14, 15, 4, 0, 1),
      o(31, 24, 24, 15, 15, 18, 0, 15, 0, NOISE), OFF(),
    ])),
    drum('Cowbell', 61, 56, P('', 7, 0, [
      o(31, 12, 12, 10, 15, 8, 0, 2, 0, SQUARE), o(31, 12, 12, 10, 15, 10, 0, 3, 0, SQUARE), OFF(), OFF(),
    ])),
    drum('Floor Tom', 40, 84, tom()),
    drum('High Conga', 67, 40, P('', 4, 0, [
      OFF(), OFF(), o(31, 16, 16, 12, 15, 34, 0, 1), o(31, 11, 11, 10, 15, 0, 0, 1),
    ], [5, 0, 0], [3, 0.03])),
    drum('Low Conga', 60, 36, P('', 4, 0, [
      OFF(), OFF(), o(31, 15, 15, 12, 15, 34, 0, 1), o(31, 10, 10, 10, 15, 0, 0, 1),
    ], [5, 0, 0], [3, 0.04])),
    drum('Tambourine', 88, 92, P('', 4, 0, [
      OFF(), OFF(), o(31, 0, 0, 12, 0, 6, 0, 15, 0, NOISE), o(31, 15, 15, 12, 15, 4, 0, 11),
    ])),
    drum('Shaker', 90, 100, P('', 7, 0, [
      OFF(), OFF(), OFF(), o(26, 19, 19, 14, 15, 3, 0, 15, 0, NOISE),
    ])),
    drum('Claves', 84, 28, P('', 4, 0, [
      OFF(), OFF(), o(31, 22, 22, 15, 15, 40, 0, 3), o(31, 19, 19, 14, 15, 0, 0, 1),
    ])),
  ];
  return melodic.concat(ext, drums);
})();
