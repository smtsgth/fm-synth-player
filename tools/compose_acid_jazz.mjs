// =====================================================================================================================
// acid jazz のオリジナル曲を作るスクリプト
// =====================================================================================================================
//
//   node tools/compose_acid_jazz.mjs     (リポジトリのルートで)
//
// 【何をするか】 tools/acid_jazz_songs.mjs に書いた曲ごとの内容 (コード進行・メロディ・ベースのリフ・編成・構成) から、
//   伴奏 (コードの和音・ベース・ギター・管の合いの手・ストリングス・ドラム) と、2 本目の管のハモりと、ソロを組み立てて、
//   songs/aj-*.mml を書き出し、songs/index.json の「Acid Jazz」の曲を入れ替える (最後に make_credits.py も呼ぶ)。
// 曲は songs/ に置くので、選んだときに読み込まれ、dist/app.js は大きくならない。
//
// 【注意】 作り直すと songs/aj-*.mml は上書きされる。.mml を手で直した曲がある場合は、実行する前に控えを取ること。
// midi_to_mml.mjs の --reset で songs/ の一覧を作り直したときは、このスクリプトを実行し直すと曲が一覧に戻る。
//
// 時間の単位はティック (4 分音符 = 48、4/4 の 1 小節 = 192)。伴奏の型は 1 小節を 16 分音符 16 個 (ステップ) で書く。
// =====================================================================================================================
import { spawnSync } from 'node:child_process';
import { readdirSync, readFileSync, unlinkSync, writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { COMPS, ENDINGS, FILLS, FORMS, GROOVES, GUITARS, INSTRUMENTS, LICKS, PERCUSSION, SONGS, STABS, STYLES } from './acid_jazz_songs.mjs';

const root = new URL('../', import.meta.url);
const BAR = 192, STEP = 12;
const GROUP = 'Acid Jazz', COMPOSER = 'オリジナル・テスト';

// ---- コード
const SCALES = {
  lydian: [0, 2, 4, 6, 7, 9, 11], ionian: [0, 2, 4, 5, 7, 9, 11], dorian: [0, 2, 3, 5, 7, 9, 10], mixo: [0, 2, 4, 5, 7, 9, 10],
  sharp9: [0, 3, 4, 5, 7, 8, 10], flat9: [0, 1, 4, 5, 7, 8, 10], whole: [0, 2, 4, 6, 8, 10, 12], sus: [0, 2, 5, 5, 7, 9, 10],
  locrian: [0, 2, 3, 5, 6, 8, 10], dim: [0, 2, 3, 5, 6, 8, 9],
};
// 根音からの半音数で、長く伸ばすと濁る音
const AVOID = { major: [1, 3, 5, 8, 10], minor: [1, 4, 8, 11], dom: [1, 5, 11], alt: [5, 11], sus: [1, 4, 11], half: [1, 4, 7, 11], dim: [1, 4, 7, 10] };
// 名前 → [和音の積み方 (根音からの半音数。鍵盤は根音を省いた形), 音階, 濁る音, 3 度, 7 度]
const QUALITIES = {
  'maj7': [[4, 7, 11, 14], 'lydian', 'major', 4, 11], 'maj9': [[4, 7, 11, 14], 'lydian', 'major', 4, 11],
  '6': [[4, 7, 9, 14], 'ionian', 'major', 4, 9],
  'm7': [[3, 7, 10, 14], 'dorian', 'minor', 3, 10], 'm9': [[3, 7, 10, 14], 'dorian', 'minor', 3, 10],
  'm11': [[3, 10, 14, 17], 'dorian', 'minor', 3, 10], 'm6': [[3, 7, 9, 14], 'dorian', 'minor', 3, 9],
  '7': [[4, 7, 10, 14], 'mixo', 'dom', 4, 10], '9': [[4, 7, 10, 14], 'mixo', 'dom', 4, 10], '13': [[4, 9, 10, 14], 'mixo', 'dom', 4, 10],
  '7#9': [[4, 10, 15, 19], 'sharp9', 'alt', 4, 10], '7b9': [[4, 10, 13, 19], 'flat9', 'alt', 4, 10], '7#5': [[4, 8, 10, 14], 'whole', 'alt', 4, 10],
  '7sus4': [[5, 7, 10, 14], 'sus', 'sus', 5, 10], '9sus4': [[5, 7, 10, 14], 'sus', 'sus', 5, 10],
  'm7b5': [[3, 6, 10, 12], 'locrian', 'half', 3, 10], 'dim7': [[3, 6, 9, 12], 'dim', 'dim', 3, 9],
};
const LETTER = { C: 0, D: 2, E: 4, F: 5, G: 7, A: 9, B: 11 };
const pc = (s) => (LETTER[s[0]] + (s[1] === '#' ? 1 : s[1] === 'b' ? -1 : 0) + 12) % 12;

const chordOf = (sym) => {
  const m = sym.match(/^([A-G][#b]?)(.*)$/);
  const q = m && QUALITIES[m[2]];
  if (!q) throw new Error('読めないコード: ' + sym);
  return { sym, root: pc(m[1]), voicing: q[0], scale: SCALES[q[1]], avoid: AVOID[q[2]], third: q[3], seventh: q[4] };
};
// "Dm9 Gm7,C7 ..." → 小節ごとのコード (1 小節に 2 つまで)
const barsOf = (str) => str.trim().split(/\s+/).map((b) => b.split(',').map(chordOf));
const chordAt = (bar, step) => bar[Math.min(bar.length - 1, Math.floor((step * bar.length) / 16))];

// ---- 音の高さと音域
const mean = (xs) => xs.reduce((a, b) => a + b, 0) / xs.length;
// 和音の高さと積み方を選ぶ: 中心の高さに近く、直前の和音から音が大きく動かないもの
const voice = (chord, prev, center) => {
  let best = null;
  for (const base of [36, 48, 60, 72]) {
    const notes = chord.voicing.map((i) => base + chord.root + i);
    for (let inv = 0; inv < notes.length; inv++) {
      const c = [...notes.slice(inv), ...notes.slice(0, inv).map((n) => n + 12)].sort((a, b) => a - b);
      let cost = Math.abs(mean(c) - center) * 1.5;
      if (prev) cost += c.reduce((s, n, i) => s + Math.abs(n - prev[Math.min(i, prev.length - 1)]), 0) * 0.25;
      if (c[c.length - 1] - c[0] > 16) cost += 4;
      for (let i = 1; i < c.length; i++) if (c[i] - c[i - 1] === 1) cost += i === 1 ? 8 : 3;
      if (!best || cost < best.cost) best = { cost, c };
    }
  }
  return best.c;
};
// ベースの根音は G1〜F#2 に置く
const bassRoot = (chord) => (36 + chord.root > 42 ? 24 + chord.root : 36 + chord.root);
// 音階の度数 (1 が根音。8 以上は上のオクターブ、0 以下は下) → 根音からの半音数
const degree = (chord, d) => {
  const i = d - 1;
  const oct = Math.floor(i / 7);
  return chord.scale[i - oct * 7] + 12 * oct;
};

// ---- メロディを読む ("r8 a >c d4 c< a4 | ..."。音長の省略は 8 分音符、オクターブは小節ごとに 4 に戻る)
const SEMI = { c: 0, d: 2, e: 4, f: 5, g: 7, a: 9, b: 11 };
const parseMelody = (str, where) => {
  const bars = str.split('|');
  if (bars.length !== 8) throw new Error(`${where}: ${bars.length} 小節あります (8 小節で書く)`);
  const notes = [];
  bars.forEach((text, bi) => {
    let oct = 4, t = 0, tie = false;
    const re = /\s*(?:([a-g])([+-]?)(\d*)(\.?)|r(\d*)(\.?)|([<>])|(&))\s*/y;
    let pos = 0;
    while (pos < text.length) {
      re.lastIndex = pos;
      const m = re.exec(text);
      if (!m) throw new Error(`${where} ${bi + 1} 小節目: 読めない所 "${text.slice(pos)}"`);
      pos = re.lastIndex;
      if (m[7]) oct += m[7] === '>' ? 1 : -1;
      else if (m[8]) tie = true;
      else {
        const isNote = m[1] !== undefined;
        const len = (isNote ? m[3] : m[5]) || '8';
        const d = (BAR / Number(len)) * ((isNote ? m[4] : m[6]) ? 1.5 : 1);
        if (isNote) {
          const midi = (oct + 1) * 12 + SEMI[m[1]] + (m[2] === '+' ? 1 : m[2] === '-' ? -1 : 0);
          const last = notes[notes.length - 1];
          if (tie && last && last.midi === midi) last.d += d;
          else notes.push({ t: bi * BAR + t, d, midi });
        }
        tie = false;
        t += d;
      }
    }
    if (t !== BAR) throw new Error(`${where} ${bi + 1} 小節目: 長さが ${t / 24} (8 分音符 8 個になるように書く): ${text}`);
  });
  return notes;
};

// ---- 乱数 (曲ごとに同じ結果になるように種を決める)
const random = (seed) => () => {
  seed = (Math.imul(seed ^ (seed >>> 15), 2246822507) + 0x6d2b79f5) >>> 0;
  return seed / 4294967296;
};
const pick = (rnd, xs) => xs[Math.floor(rnd() * xs.length)];

// ---- 伴奏の型 (16 ステップ) を読む: 'x' で鳴らし始め、'-' で伸ばし、'.' は休み
const hits = (pattern) => {
  const out = [];
  for (let i = 0; i < pattern.length; i++) {
    if (pattern[i] === '.' || pattern[i] === '-') continue;
    let n = 1;
    while (pattern[i + n] === '-') n++;
    out.push({ step: i, len: n, ch: pattern[i] });
  }
  return out;
};

// ---- 1 曲を組み立てる
const compose = (song, index) => {
  const style = { ...STYLES[song.s], ...song };
  const rnd = random(1000 + index * 7919);
  const A = barsOf(song.a), B = barsOf(song.b);
  if (A.length !== 8 || B.length !== 8) throw new Error(`${song.n}: コードは 8 小節ずつ書く`);
  const inst = (key) => {
    const i = INSTRUMENTS[key];
    if (!i) throw new Error(`${song.n}: 楽器 "${key}" がありません`);
    return { patch: i[0], label: i[1], shift: i[2] ?? 0 };
  };
  const melodyA = parseMelody(song.A, `${song.n} A`), melodyB = parseMelody(song.B, `${song.n} B`);

  // トラック: 名前 → { inst, vol, pan, q, events }
  const tracks = {};
  const add = (name, key, opts, t, d, notes) => {
    if (!tracks[name]) tracks[name] = { inst: inst(key), ...opts, events: [] };
    tracks[name].events.push({ t, d, notes: notes.map((n) => n + tracks[name].inst.shift) });
  };
  const T = {
    lead: ['A', style.lead, { vol: 12, pan: 60, q: 8 }], second: ['B', style.second, { vol: 10, pan: 80, q: 8 }],
    comp: ['C', style.comp, { vol: 9, pan: 42, q: 7 }], bass: ['D', style.bass, { vol: 12, pan: 64, q: 7 }],
    guitar: ['E', style.guitar, { vol: 8, pan: 94, q: 5 }], stab: ['F', style.stab, { vol: 9, pan: 74, q: 7 }],
    pad: ['G', style.pad, { vol: 6, pan: 52, q: 8 }], solo: ['H', style.solo, { vol: 12, pan: 58, q: 8 }],
    solo2: ['I', style.solo2 ?? style.solo, { vol: 12, pan: 72, q: 8 }],
  };
  const put = (role, t, d, notes) => {
    const [name, key, opts] = T[role];
    if (key) add(name, key, opts, t, d, notes);
  };

  // スウィングの曲は 8 分単位のフレーズだけを使う (16 分があると譜割りが細かくなるため)
  const eighths = (l) => l.split(' ').every((t) => Number(t.split(':')[1]) % 2 === 0);
  const licks = style.swing ? LICKS.filter(eighths) : LICKS;
  const endings = style.swing ? ENDINGS.filter(eighths) : ENDINGS;
  const drumBars = [];
  const prev = { comp: null, guitar: null, stab: null, pad: null };
  let soloLast = 72;
  const form = FORMS[style.form];
  const sections = form.split(' ').flatMap((code) => {
    const kind = { I: [4, A], J: [8, A], A: [8, A], H: [8, A], B: [8, B], M: [8, B], S: [8, A], T: [8, B], K: [4, A], O: [4, A] }[code];
    if (!kind) throw new Error('不明な構成: ' + code);
    return [{ code, n: kind[0], chords: kind[1].slice(0, kind[0]) }];
  });
  const endChord = [song.end ? chordOf(song.end) : A[0][0]];
  sections.forEach((s) => {
    if (s.code === 'O') s.chords = [A[0], A[1], A[0], endChord];
  });
  const flat = sections.flatMap((s) => s.chords.map((c, i) => ({ s, i, chords: c })));

  flat.forEach(({ s, i, chords }, bar) => {
    const t0 = bar * BAR;
    const code = s.code;
    const isEnd = code === 'O' && i === s.n - 1;
    const next = flat[bar + 1]?.chords ?? chords;
    const introQuiet = (code === 'I' && i < 2) || (code === 'J' && i < 4);
    const isBreak = code === 'K';

    // ---- ドラム
    const steps = Array.from({ length: 16 }, () => ({}));
    const lay = (kit) => {
      for (const [letter, pattern] of Object.entries(kit)) {
        for (let k = 0; k < 16; k++) if (pattern[k] === 'x' || pattern[k] === 'o') steps[k][letter] = pattern[k];
      }
    };
    if (isEnd) {
      steps[0] = { B: 'x', C: 'x' };
    } else {
      lay(GROOVES[style.groove]);
      if (!introQuiet) for (const p of style.perc ?? []) lay(PERCUSSION[p]);
      const lastOfSection = i === s.n - 1 && bar < flat.length - 1;
      if (lastOfSection) {
        const fill = pick(rnd, FILLS);
        const from = Math.min(...Object.values(fill).map((p) => p.search(/[xo]/)));
        for (let k = from; k < 16; k++) for (const l of ['S', 'T', 'M', 'L', 'F']) delete steps[k][l];
        lay(fill);
      }
      if (i === 0 && bar > 0) steps[0].C = 'x';
    }
    drumBars.push(steps);

    // ---- ベース
    if (isEnd) {
      put('bass', t0, BAR, [bassRoot(chords[0])]);
    } else if (style.riff === 'walk') {
      const shapes = [['R', '3', '5', 'c'], ['R', '5', '6', 'c'], ['O', '7', '5', 'c'], ['R', '2', '3', 'c']];
      const shape = shapes[bar % shapes.length];
      for (let k = 0; k < 4; k++) {
        const c = chordAt(chords, k * 4);
        const key = chords.length === 2 ? ['R', k === 1 ? '5' : 'c', 'R', 'c'][k] : shape[k];
        const target = k === 3 ? next[0] : chords[chords.length - 1];
        put('bass', t0 + k * 48, 48, [bassNote(key, c, target)]);
      }
    } else {
      const riff = style.riff.length >= 32 ? style.riff.slice((bar % 2) * 16, (bar % 2) * 16 + 16) : style.riff;
      for (const h of hits(riff)) {
        const c = chordAt(chords, h.step);
        const target = chords.length === 2 && h.step < 8 ? chords[1] : next[0];
        put('bass', t0 + h.step * STEP, h.len * STEP, [bassNote(h.ch, c, target)]);
      }
    }

    // ---- 和音 (鍵盤)・ギター・管の合いの手・ストリングス
    if (isEnd) {
      prev.comp = voice(chords[0], prev.comp, 62);
      put('comp', t0, BAR, prev.comp);
      put('stab', t0, BAR, voice(chords[0], prev.stab, 70).slice(1));
      put('pad', t0, BAR, voice(chords[0], prev.pad, 60));
    } else {
      if (!introQuiet && !isBreak) {
        for (const h of hits(COMPS[style.compPat])) {
          prev.comp = voice(chordAt(chords, h.step), prev.comp, 62);
          put('comp', t0 + h.step * STEP, h.len * STEP, prev.comp);
        }
        if (style.guitarPat) {
          for (const h of hits(GUITARS[style.guitarPat])) {
            prev.guitar = voice(chordAt(chords, h.step), prev.guitar, 67);
            put('guitar', t0 + h.step * STEP, h.len * STEP, prev.guitar.slice(1));
          }
        }
      }
      if (code === 'B' || code === 'M' || code === 'H' || ((code === 'S' || code === 'T') && i >= 4)) {
        for (const h of hits(STABS[style.stabPat ?? 'late'])) {
          prev.stab = voice(chordAt(chords, h.step), prev.stab, 70);
          put('stab', t0 + h.step * STEP, h.len * STEP, prev.stab.slice(1));
        }
      }
      if (code === 'B' || code === 'M' || code === 'H' || code === 'T') {
        chords.forEach((c, k) => {
          prev.pad = voice(c, prev.pad, 60);
          put('pad', t0 + (k * BAR) / chords.length, BAR / chords.length, prev.pad);
        });
      }
    }

    // ---- メロディ (A・B) とハモり。後奏は A の 1・2・1 小節目をもう一度
    const melody = { A: melodyA, H: melodyA, B: melodyB, M: melodyB, O: melodyA }[code];
    if (melody && !isEnd) {
      const from = (code === 'O' ? [0, 1, 0][i] : i) * BAR;
      for (const n of melody.filter((n) => n.t >= from && n.t < from + BAR)) {
        const t = t0 + (n.t - from);
        put('lead', t, n.d, [n.midi]);
        if (code === 'H' || code === 'M' || code === 'O') put('second', t, n.d, [harmony(n.midi, chordAt(chords, Math.floor((n.t % BAR) / STEP)), n.d)]);
      }
    }
    if (isEnd) {
      const c = chords[0];
      const fifth = 60 + ((c.root + 7) % 12) + (((c.root + 7) % 12) < 4 ? 12 : 0);
      put('lead', t0, BAR, [fifth]);
      put('second', t0, BAR, [harmony(fifth, c, BAR)]);
    }

    // ---- ソロ: 4 小節ごとに「短いフレーズ a、b、a、締め」の形
    if (code === 'S' || code === 'T') {
      if (i % 4 === 0) s.phrase = [pick(rnd, licks), pick(rnd, licks)];
      const lick = i % 4 === 3 ? pick(rnd, endings) : s.phrase[i % 2];
      let step = 0;
      let shift = null;
      for (const token of lick.trim().split(/\s+/)) {
        const [what, len] = token.split(':');
        const n = Number(len);
        if (what !== '.') {
          const c = chordAt(chords, step);
          const mod = what[0] === 'b' ? -1 : what[0] === '#' ? 1 : 0;
          const base = 60 + c.root - (c.root > 6 ? 12 : 0);
          let midi = base + degree(c, Number(mod ? what.slice(1) : what)) + mod;
          if (shift === null) {
            const fits = [-24, -12, 0, 12, 24].filter((k) => midi + k >= 62 && midi + k <= 81);
            shift = fits.sort((x, y) => Math.abs(midi + x - soloLast) - Math.abs(midi + y - soloLast))[0] ?? 0;
          }
          midi += shift;
          while (midi > 86) midi -= 12;
          while (midi < 57) midi += 12;
          // 長く伸ばす音が和音の音と半音でぶつかるとき (maj7 の根音など) は、すぐ近くの構成音にする
          if (n >= 4) midi = resolve(midi, c);
          soloLast = midi;
          put(code === 'S' ? 'solo' : 'solo2', t0 + step * STEP, n * STEP, [midi]);
        }
        step += n;
      }
      if (step !== 16) throw new Error('フレーズの長さが 16 でない: ' + lick);
    }
  });

  return { tracks, drumBars, bars: flat.length, melodyA, melodyB, A, B };
};

// ベースのリフの文字 → 音 (R 根音、O 1 オクターブ上、5 5 度、d 下の 5 度、3 3 度、7 7 度、c 次のコードへの半音の経過音)
function bassNote(ch, chord, target) {
  const low = bassRoot(chord);
  if (ch === 'c') {
    const to = bassRoot(target);
    return to >= low ? to - 1 : to + 1;
  }
  const up = { R: 0, O: 12, 5: 7, d: -5, 3: chord.third, 4: 5, 6: 9, 7: chord.seventh, 9: 14, 2: 2, b: 6 }[ch];
  if (up === undefined) throw new Error('リフの文字がありません: ' + ch);
  return low + up;
}

// 和音の構成音でなく、構成音と半音の関係になる音を、近い構成音に変える
function resolve(midi, chord) {
  const tones = chord.voicing.map((i) => (chord.root + i) % 12);
  const at = (m) => (m + 120) % 12;
  if (tones.includes(at(midi)) || !(tones.includes(at(midi + 1)) || tones.includes(at(midi - 1)))) return midi;
  return [-1, 1, -2, 2, -3, 3].map((k) => midi + k).find((m) => tones.includes(at(m))) ?? midi;
}

// ハモり: 短い音はコードの音階で 3 度下。長い音 (4 分音符以上) と、3 度下が和音と半音でぶつかるときは、すぐ下のコードの構成音
function harmony(midi, chord, d) {
  const tones = new Set(chord.voicing.map((i) => i % 12));
  if (chord.seventh !== 11) tones.add(0); // maj7 の和音では、根音は長 7 度とぶつかるので使わない
  const rel = (x) => (x - chord.root + 120) % 12;
  const third = thirdBelow(midi, chord);
  const smooth = tones.has(rel(third)) || !(tones.has((rel(third) + 1) % 12) || tones.has((rel(third) + 11) % 12));
  if (d < 48 && smooth) return third;
  for (let x = midi - 3; x >= midi - 9; x--) if (tones.has(rel(x))) return x;
  return midi - 12;
}

// コードの音階で 3 度下の音 (音階に無い音は短 3 度下)
function thirdBelow(midi, chord) {
  const rel = (midi - chord.root + 120) % 12;
  const i = chord.scale.indexOf(rel);
  if (i < 0) return midi - 3;
  const j = (i + 5) % 7;
  return midi - ((rel - (chord.scale[j] % 12) + 12) % 12);
}

// ---- MML に書き出す
const SHARPS = ['c', 'c+', 'd', 'd+', 'e', 'f', 'f+', 'g', 'g+', 'a', 'a+', 'b'];
const FLATS = ['c', 'd-', 'd', 'e-', 'e', 'f', 'g-', 'g', 'a-', 'a', 'b-', 'b'];
const KEYS = {
  C: 0, G: 1, D: 2, A: 3, E: 4, F: -1, Bb: -2, Eb: -3, Ab: -4, Db: -5,
  Am: 0, Em: 1, Bm: 2, 'F#m': 3, 'C#m': 4, 'G#m': 5, Dm: -1, Gm: -2, Cm: -3, Fm: -4, Bbm: -5, Ebm: -6,
};
// スウィング: 8 分を 3 連符の位置 (2:1) にずらす。楽譜エディタでは 3 連符として表示される
const swung = (t, swing) => {
  if (!swing) return t;
  const r = t % 48;
  return t - r + ({ 12: 16, 24: 32, 36: 40 }[r] ?? r);
};
// 長さを音長の記号に分ける (分けたものはタイでつなぐ)。スウィングでずれた長さは 3 連符の音価で表す
const STRAIGHT = [[192, '1'], [144, '2.'], [96, '2'], [72, '4.'], [48, '4'], [36, '8.'], [24, '8'], [18, '16.'], [12, '16']];
const TRIPLET = [[192, '1'], [144, '2.'], [96, '2'], [64, '3'], [48, '4'], [32, '6'], [16, '12'], [8, '24']];
const lengths = (ticks) => {
  const out = [];
  let rest = ticks;
  for (const [v, s] of ticks % 12 ? TRIPLET : STRAIGHT) {
    while (rest >= v) {
      out.push(s);
      rest -= v;
    }
  }
  return rest > 0 ? ['%' + ticks] : out;
};
const restText = (ticks) => lengths(ticks).map((l) => 'r' + l).join('');

const barTexts = (events, bars, names, swing) => {
  const list = events.map((e) => {
    const t = swung(e.t, swing);
    return { t, d: swung(e.t + e.d, swing) - t, notes: e.notes };
  }).sort((a, b) => a.t - b.t);
  const out = [];
  let k = 0, pos = 0;
  for (let b = 0; b < bars; b++) {
    const end = (b + 1) * BAR;
    let text = '', oct = null;
    const to = (o) => {
      if (o === oct) return '';
      const s = oct !== null && Math.abs(o - oct) === 1 ? (o > oct ? '>' : '<') : 'o' + o;
      oct = o;
      return s;
    };
    while (k < list.length && list[k].t < end) {
      const e = list[k++];
      if (e.t < pos) throw new Error('音が重なっています (t=' + e.t + ')');
      if (e.t > pos) text += restText(e.t - pos);
      const notes = [...new Set(e.notes)].sort((a, b) => a - b);
      const name = (m) => names[m % 12];
      const octave = (m) => Math.floor(m / 12) - 1;
      let head = to(octave(notes[0]));
      if (notes.length === 1) head += name(notes[0]);
      else {
        let cur = octave(notes[0]);
        head += "'" + notes.map((m) => {
          let s = '';
          while (octave(m) > cur) {
            s += '>';
            cur++;
          }
          return s + name(m);
        }).join('') + "'";
      }
      text += head + lengths(e.d).join('&');
      pos = e.t + e.d;
    }
    if (pos < end) {
      text += restText(end - pos);
      pos = end;
    }
    out.push(text);
  }
  return out;
};

const VOLUME = { B: 13, S: 13, H: 8, O: 9, C: 11, Y: 10, W: 10, K: 8, G: 10, U: 10, N: 9, X: 6, P: 11, T: 12, M: 12, L: 12, F: 12 };
const GHOST = 6;
const drumTexts = (drumBars, swing) => drumBars.map((steps, bar) => {
  const at = steps.map((s, k) => ({ t: swung(bar * BAR + k * STEP, swing), s })).filter((x) => Object.keys(x.s).length);
  let text = '', vol = null, pos = bar * BAR;
  at.forEach((x, i) => {
    if (x.t > pos) text += restText(x.t - pos);
    const end = i + 1 < at.length ? at[i + 1].t : (bar + 1) * BAR;
    let letters = Object.keys(x.s);
    if (letters.includes('O')) letters = letters.filter((l) => l !== 'H');
    const v = Math.max(...letters.map((l) => (x.s[l] === 'o' ? GHOST : VOLUME[l])));
    if (v !== vol) {
      text += 'v' + v;
      vol = v;
    }
    text += letters.join('') + lengths(end - x.t).join('&');
    pos = end;
  });
  if (pos < (bar + 1) * BAR) text += restText((bar + 1) * BAR - pos);
  return text;
});

// 同じ並びが続く所は [ ]n にまとめる (4・2・1 小節の単位)
const compress = (bars) => {
  const out = [];
  let i = 0;
  while (i < bars.length) {
    let found = false;
    for (const p of [4, 2, 1]) {
      const unit = bars.slice(i, i + p).join(' ');
      let k = 1;
      while (i + p * (k + 1) <= bars.length && bars.slice(i + p * k, i + p * (k + 1)).join(' ') === unit) k++;
      if (k > 1 && unit.length * (k - 1) > 8) {
        out.push({ text: `[${unit}]${k}`, bars: p * k });
        i += p * k;
        found = true;
        break;
      }
    }
    if (!found) {
      out.push({ text: bars[i], bars: 1 });
      i++;
    }
  }
  return out;
};
const lines = (name, bars) => {
  const out = [];
  let line = '';
  for (const b of compress(bars)) {
    if (line && line.length + b.text.length > 110) {
      out.push(name + ' ' + line);
      line = '';
    }
    line += (line ? ' | ' : '') + b.text;
  }
  if (line) out.push(name + ' ' + line);
  return out.join('\n');
};

const mmlOf = (song, c) => {
  const style = { ...STYLES[song.s], ...song };
  const key = KEYS[song.k];
  if (key === undefined) throw new Error(`${song.n}: 調 "${song.k}" がありません`);
  const names = key < 0 ? FLATS : SHARPS;
  const swing = style.swing;
  const part = Object.entries(c.tracks).sort(([a], [b]) => (a < b ? -1 : 1));
  const header = [
    `; ${song.n} — このアプリ用に作ったオリジナル曲 (acid jazz)`,
    `; ♩=${song.t} ${song.k}  ${part.map(([n, p]) => `${n}:${p.inst.label}`).join(' ')} R:ドラム`,
    `#key ${key}`,
  ];
  const body = part.map(([name, p], i) => {
    const head = `${name} ${i === 0 ? `t${song.t} ` : ''}@${p.inst.patch} v${p.vol} p${p.pan} q${p.q}`;
    return head + '\n' + lines(name, barTexts(p.events, c.bars, names, swing));
  });
  return [...header, ...body, lines('R', drumTexts(c.drumBars, swing))].join('\n') + '\n';
};

// ---- メロディの点検: 長い音や拍の頭の音が、コードと濁っていないか
const lint = (song, c) => {
  const warnings = [];
  for (const [label, melody, chords] of [['A', c.melodyA, c.A], ['B', c.melodyB, c.B]]) {
    for (const n of melody) {
      const bar = Math.floor(n.t / BAR);
      const chord = chordAt(chords[bar], Math.floor((n.t % BAR) / STEP));
      const rel = (n.midi - chord.root + 120) % 12;
      const strong = n.d >= 48 || (n.t % 48 === 0 && n.d >= 24);
      if (strong && chord.avoid.includes(rel)) warnings.push(`${song.n} ${label}${bar + 1}: ${SHARPS[n.midi % 12]} (根音から ${rel}) が ${chord.sym} と濁る`);
    }
  }
  return warnings;
};

// ---- 全曲を書き出す
const slugs = new Set();
const entries = [];
const warnings = [];
SONGS.forEach((song, i) => {
  if (slugs.has(song.f)) throw new Error('ファイル名の重複: ' + song.f);
  slugs.add(song.f);
  const c = compose(song, i);
  const file = `aj-${song.f}.mml`;
  writeFileSync(new URL('songs/' + file, root), mmlOf(song, c));
  warnings.push(...lint(song, c));
  entries.push({ group: GROUP, name: song.n, file, reading: song.y, composer: COMPOSER });
});
for (const f of readdirSync(new URL('songs/', root))) {
  if (f.startsWith('aj-') && f.endsWith('.mml') && !slugs.has(f.slice(3, -4))) unlinkSync(new URL('songs/' + f, root));
}
// songs/index.json の Acid Jazz の曲を入れ替える (一覧の先頭に置く)
const indexUrl = new URL('songs/index.json', root);
const others = JSON.parse(readFileSync(indexUrl, 'utf8')).filter((e) => e.group !== GROUP);
writeFileSync(indexUrl, JSON.stringify([...entries, ...others]));
spawnSync('python3', [fileURLToPath(new URL('tools/make_credits.py', root))], { stdio: 'inherit' });
for (const w of warnings) console.log('注意:', w);
console.log(`${entries.length} 曲を書き出しました (注意 ${warnings.length} 件)`);
