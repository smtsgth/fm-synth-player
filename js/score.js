/*
 * score.js — 楽譜エディタ
 *
 * MML ⇄ 楽譜モデルの相互変換、五線譜の描画 (canvas)、マウス・キーボードによる編集。
 * 楽譜を編集すると MML を生成し直して MML 欄へ書き戻す (FMApp.setMML)。
 *
 * モデル
 *   score = { meter: [拍子の分子, 分母], key: 調号 (♯ の数、♭ は負), tempos: [{tick, bpm}], endTick, parts: [part] }
 *   part  = { name, rhythm, patch, vol, pan, q, clef, notes: [note] }   (notes は tick 順)
 *   note  = { tick, len, note, vol?, patch?, pan?, q?, slur? }           メロディ。同じ tick の音は和音 (長さをそろえる)
 *         = { tick, len, drum, vol? }                                    リズム (drum = DRUMS の番号)
 *   vol / patch / pan / q はパートの既定値と違うときだけ持つ。
 */
(() => {
  'use strict';

  const App = window.FMApp;
  if (!App) return;
  const $ = (s) => document.querySelector(s);
  const TPQ = MML.TPQ;
  const WHOLE = TPQ * 4;
  const DRUMS = MML.DRUMS;
  const MAX_MELODIC = MML.MAX_TRACKS;
  const clamp = (v, lo, hi) => Math.min(hi, Math.max(lo, v));
  const LETTER_OF_PC = [0, 0, 1, 1, 2, 3, 3, 4, 4, 5, 5, 6];
  const ACC_OF_PC = [0, 1, 0, 1, 0, 0, 1, 0, 1, 0, 1, 0];
  const NATURAL_PC = [0, 2, 4, 5, 7, 9, 11];
  const MML_NAME = ['c', 'c+', 'd', 'd+', 'e', 'f', 'f+', 'g', 'g+', 'a', 'a+', 'b'];
  const NOTE_MIN = 12, NOTE_MAX = 119; // MML で書ける範囲 (o0 c 〜 o8 b)
  const LETTERS = 'cdefgab';

  // ---------------------------------------------------------------- 調号と音名の綴り
  const SHARP_ORDER = [3, 0, 4, 1, 5, 2, 6]; // F C G D A E B (C = 0 … B = 6)
  const FLAT_ORDER = [6, 2, 5, 1, 4, 0, 3];  // B E A D G C F
  const KEY_CACHE = new Map();
  // 調号 k での各音名 (C〜B) の変化 (+1 / -1 / 0)
  function keyAccs(k) {
    if (!KEY_CACHE.has(k)) {
      const a = [0, 0, 0, 0, 0, 0, 0];
      if (k > 0) for (let i = 0; i < k; i++) a[SHARP_ORDER[i]] = 1;
      else for (let i = 0; i < -k; i++) a[FLAT_ORDER[i]] = -1;
      KEY_CACHE.set(k, a);
    }
    return KEY_CACHE.get(k);
  }
  const diatonicNat = (nat) => (Math.floor(nat / 12) - 1) * 7 + LETTER_OF_PC[((nat % 12) + 12) % 12];
  // MIDI ノート番号を調号に合わせて綴る → { d: 全音階番号 (オクターブ×7 + 音名), acc: -1 / 0 / +1 }
  function spell(midi, k) {
    const ka = keyAccs(k);
    const pc = midi % 12;
    for (let L = 0; L < 7; L++) {
      if ((NATURAL_PC[L] + ka[L] + 12) % 12 === pc) return { d: diatonicNat(midi - ka[L]), acc: ka[L] };
    }
    if (!ACC_OF_PC[pc]) return { d: diatonicNat(midi), acc: 0 };
    return k >= 0 ? { d: diatonicNat(midi - 1), acc: 1 } : { d: diatonicNat(midi + 1), acc: -1 };
  }
  const KEY_NAMES = {
    0: 'ハ長調 / イ短調', 1: 'ト長調 / ホ短調', 2: 'ニ長調 / ロ短調', 3: 'イ長調 / 嬰ヘ短調', 4: 'ホ長調 / 嬰ハ短調',
    5: 'ロ長調 / 嬰ト短調', 6: '嬰ヘ長調 / 嬰ニ短調', 7: '嬰ハ長調 / 嬰イ短調', '-1': 'ヘ長調 / ニ短調', '-2': '変ロ長調 / ト短調',
    '-3': '変ホ長調 / ハ短調', '-4': '変イ長調 / ヘ短調', '-5': '変ニ長調 / 変ロ短調', '-6': '変ト長調 / 変ホ短調', '-7': '変ハ長調 / 変イ短調',
  };
  // 音符の高さから調を推定する (音階から外れる音が一番少ない調。同じなら調号の少ない方)
  function detectKey(parts) {
    const w = new Array(12).fill(0);
    for (const p of parts) if (!p.rhythm) for (const n of p.notes) w[n.note % 12] += n.len;
    const total = w.reduce((a, b) => a + b, 0);
    if (!total) return 0;
    let best = 0, bestOut = Infinity;
    for (const k of [0, 1, -1, 2, -2, 3, -3, 4, -4, 5, -5, 6, -6]) {
      const ka = keyAccs(k);
      const inScale = new Set(NATURAL_PC.map((pc, L) => (pc + ka[L] + 12) % 12));
      let out = 0;
      for (let pc = 0; pc < 12; pc++) if (!inScale.has(pc)) out += w[pc];
      if (out < bestOut - total * 0.01) { best = k; bestOut = out; }
    }
    return best;
  }

  // ================================================================== モデル
  let score = emptyScore();
  let cur = 0;               // 選択中のパート
  let cursor = 0;            // 入力カーソル (tick)
  let sel = new Set();       // 選択中の音符 (cur パート内)
  let mode = 'input';
  let baseLen = 24, dotted = false, triplet = false, chordMode = false;
  const undoStack = [], redoStack = [];
  let clip = null;

  function emptyScore() {
    return {
      meter: [4, 4], key: 0, tempos: [{ tick: 0, bpm: 120 }], endTick: WHOLE * 8,
      parts: [newPart('A', false, 0)],
    };
  }
  function newPart(name, rhythm, patch = 0) {
    return { name, rhythm, patch, vol: 12, pan: 64, q: 7, clef: 'auto', notes: [] };
  }
  const barTicks = () => Math.round((WHOLE * score.meter[0]) / score.meter[1]);
  const curLen = () => {
    let t = baseLen;
    if (dotted) t *= 1.5;
    if (triplet) t = (t * 2) / 3;
    return Math.max(1, Math.round(t));
  };
  const melodicCount = () => score.parts.filter((p) => !p.rhythm).length;
  const notesEnd = () => score.parts.reduce((m, p) => p.notes.reduce((mm, n) => Math.max(mm, n.tick + n.len), m), 0);
  const songEnd = () => Math.max(score.endTick, notesEnd());
  const sortNotes = (p) => p.notes.sort((a, b) => a.tick - b.tick || (a.drum ?? a.note) - (b.drum ?? b.note));

  // ---------------------------------------------------------------- MML → 楽譜
  function importMML(text) {
    const res = MML.compile(text);
    const s = { meter: [4, 4], key: 0, tempos: res.tempos.length ? res.tempos : [{ tick: 0, bpm: 120 }], endTick: res.endTick, parts: [] };
    const mm = /^\s*#meter\s+(\d+)\s*\/\s*(\d+)/m.exec(text);
    if (mm) {
      const n = clamp(+mm[1], 1, 32), d = +mm[2];
      if ([1, 2, 4, 8, 16].includes(d)) s.meter = [n, d];
    }
    const km = /^\s*#key\s+([+-]?\d+)/m.exec(text);
    for (const t of res.tracks) {
      const p = newPart(t.name, t.rhythm);
      const src = t.notes;
      if (src.length) {
        const f = src[0];
        p.vol = f.vol;
        if (!t.rhythm) {
          p.patch = f.patch;
          p.pan = f.pan;
          const fq = src.find((n) => !n.legato);
          if (fq) p.q = gateToQ(fq);
        }
      }
      for (const n of src) {
        if (t.rhythm) {
          const o = { tick: n.tick, len: n.len, drum: n.drum };
          if (n.vol !== p.vol) o.vol = n.vol;
          p.notes.push(o);
          continue;
        }
        const o = { tick: n.tick, len: n.len, note: n.note };
        if (n.vol !== p.vol) o.vol = n.vol;
        if (n.patch !== p.patch) o.patch = n.patch;
        if (n.pan !== p.pan) o.pan = n.pan;
        if (n.legato) o.slur = true;
        else {
          const q = gateToQ(n);
          if (q !== p.q) o.q = q;
        }
        p.notes.push(o);
      }
      sortNotes(p);
      s.parts.push(p);
    }
    if (!s.parts.length) s.parts.push(newPart('A', false, 0));
    if (!s.endTick) s.endTick = Math.round((WHOLE * s.meter[0]) / s.meter[1]) * 8;
    s.key = km ? clamp(+km[1], -7, 7) : detectKey(s.parts);
    return { score: s, errors: res.errors };
  }
  function gateToQ(n) {
    if (n.len <= 0) return 7;
    if (n.gate <= 1 && n.len > 1) return 1;
    return clamp(Math.round((n.gate * 8 / n.len) * 100) / 100, 1, 8);
  }

  // ---------------------------------------------------------------- 楽譜 → MML
  // 1 つの音長を表す MML の書き方 (4, 8., 12 など)
  const LEN_TOKENS = new Map();
  (() => {
    for (const n of [1, 2, 4, 8, 16, 32, 64]) {
      const t = WHOLE / n;
      LEN_TOKENS.set(t, String(n));
      if (n <= 32) LEN_TOKENS.set(t * 1.5, `${n}.`);
      if (n <= 16) LEN_TOKENS.set(t * 1.75, `${n}..`);
    }
    for (const n of [3, 6, 12, 24, 48, 96]) if (!LEN_TOKENS.has(WHOLE / n)) LEN_TOKENS.set(WHOLE / n, String(n));
  })();
  const GREEDY = [...LEN_TOKENS.keys()].filter((t) => Number.isInteger(t)).sort((a, b) => b - a);
  function lenParts(ticks) {
    if (LEN_TOKENS.has(ticks)) return [LEN_TOKENS.get(ticks)];
    const out = [];
    let rem = ticks;
    while (rem > 0 && out.length < 4) {
      const t = GREEDY.find((g) => g <= rem);
      if (!t) break;
      out.push(LEN_TOKENS.get(t));
      rem -= t;
    }
    if (rem > 0 || out.length > 3) return [`%${ticks}`];
    return out;
  }
  const fmtNum = (v) => String(Math.round(v * 100) / 100);

  function exportMML(s, title) {
    const bar = Math.round((WHOLE * s.meter[0]) / s.meter[1]);
    const key = s.key == null ? detectKey(s.parts) : s.key;
    const lines = [`#meter ${s.meter[0]}/${s.meter[1]}`, `#key ${key}   ; ${KEY_NAMES[key]}`, `; ${title || '楽譜エディタで編集した曲'}`];
    const end = Math.max(s.endTick, ...s.parts.map((p) => p.notes.reduce((m, n) => Math.max(m, n.tick + n.len), 0)));
    // テンポ変更はどこかのパートの「音の切れ目」に書く必要があるので、置けるパートを選ぶ
    const tempoAt = s.parts.map(() => []);
    const sortedTempos = s.tempos.slice().sort((a, b) => a.tick - b.tick);
    for (const tp of sortedTempos) {
      let pi = 0;
      if (tp.tick > 0) {
        pi = s.parts.findIndex((p) => p.rhythm || !p.notes.some((n) => n.tick < tp.tick && n.tick + n.len > tp.tick));
        if (pi < 0) pi = 0;
      }
      tempoAt[pi].push(tp);
    }
    s.parts.forEach((p, pi) => {
      const out = [];
      const tempos = tempoAt[pi];
      const cutTicks = tempos.map((t) => t.tick);
      emitPart(p, out, bar, cutTicks, tempos, pi === 0 ? end : 0, key);
      // 4 小節ごとに改行
      const prefix = p.name.padEnd(3, ' ');
      let line = '', bars = 0;
      for (const tok of out) {
        if (tok === '|') {
          bars++;
          if (bars % 4 === 0) { lines.push(prefix + line.trim()); line = ''; continue; }
          line += ' | ';
          continue;
        }
        line += (line && !line.endsWith(' ') ? ' ' : '') + tok;
      }
      if (line.trim() || !p.notes.length) lines.push(prefix + line.trim());
    });
    return lines.join('\n') + '\n';
  }

  // パート 1 つ分のトークン列を作る
  function emitPart(p, out, bar, cutTicks, tempos, padTo, key) {
    let tick = 0;
    let oct = null;
    const st = { patch: p.patch, vol: p.vol, pan: p.pan, q: p.q };
    const head = [];
    if (!p.rhythm) head.push(`@${p.patch}`);
    head.push(`v${p.vol}`);
    if (!p.rhythm) head.push(`p${p.pan}`, `q${fmtNum(p.q)}`);
    const defLen = mostCommonLen(p);
    head.push(`l${LEN_TOKENS.get(defLen) || 4}`);
    const defTok = LEN_TOKENS.get(defLen) || '4';
    let ti = 0;
    const pushTempoUpTo = (t) => {
      while (ti < tempos.length && tempos[ti].tick <= t) { out.push(`t${fmtNum(tempos[ti].bpm)}`); ti++; }
    };
    pushTempoUpTo(0);
    out.push(...head);
    // 既定の音長 (l) と同じなら省略する。タイでつなぐ 2 つ目以降は省略できない
    const lenTok = (ticks) => lenParts(ticks).map((x, i) => (i === 0 && x === defTok ? '' : x));
    padTo = Math.max(padTo, ...tempos.map((t) => t.tick));
    // 時刻 a〜b を、小節線とテンポ変更の位置で区切る
    const cuts = (a, b) => {
      const pts = [];
      let t = Math.floor(a / bar) * bar + bar;
      for (; t < b; t += bar) pts.push(t);
      for (const c of cutTicks) if (c > a && c < b) pts.push(c);
      return [...new Set(pts)].sort((x, y) => x - y);
    };
    const barMark = (t) => { if (t > 0 && t % bar === 0) out.push('|'); };
    const rest = (a, b) => {
      let s0 = a;
      for (const c of [...cuts(a, b), b]) {
        barMark(s0);
        pushTempoUpTo(s0);
        const toks = lenTok(c - s0);
        out.push('r' + toks.join('&'));
        s0 = c;
      }
    };
    const setOct = (o) => {
      if (oct === o) return;
      if (oct != null && o === oct + 1) out.push('>');
      else if (oct != null && o === oct - 1) out.push('<');
      else out.push(`o${o}`);
      oct = o;
    };

    if (p.rhythm) {
      // 同じ時刻の打撃をまとめる
      const groups = [];
      for (const n of p.notes) {
        const g = groups[groups.length - 1];
        if (g && g.tick === n.tick) { g.hits.push(n); g.len = Math.max(g.len, n.len); }
        else groups.push({ tick: n.tick, len: n.len, hits: [n] });
      }
      groups.forEach((g, gi) => {
        if (g.tick > tick) rest(tick, g.tick);
        else if (g.tick < tick) return; // 前の打撃と重なる (通常は起きない)
        const next = gi + 1 < groups.length ? groups[gi + 1].tick : Infinity;
        const e = Math.min(g.tick + g.len, next);
        const vol = Math.max(...g.hits.map((h) => h.vol ?? p.vol));
        barMark(g.tick);
        pushTempoUpTo(g.tick);
        if (vol !== st.vol) { out.push(`v${vol}`); st.vol = vol; }
        const letters = [...new Set(g.hits.map((h) => h.drum))].sort((a, b) => a - b).map((k) => DRUMS[k]).join('');
        const cs = cuts(g.tick, e);
        const first = cs.length ? cs[0] : e;
        const toks = lenTok(first - g.tick);
        out.push(letters + toks[0]);
        if (toks.length > 1) out.push('r' + toks.slice(1).join('&'));
        if (cs.length) rest(first, e);
        tick = e;
      });
    } else {
      // 同じ時刻の音を和音にまとめる
      const groups = [];
      for (const n of p.notes) {
        const g = groups[groups.length - 1];
        if (g && g.tick === n.tick) { g.notes.push(n); g.len = Math.max(g.len, n.len); }
        else groups.push({ tick: n.tick, len: n.len, notes: [n] });
      }
      const spelled = (midi) => {
        const sp = spell(clamp(midi, NOTE_MIN, NOTE_MAX), key);
        return { oct: clamp(Math.floor(sp.d / 7), 0, 8), name: LETTERS[sp.d % 7] + (sp.acc > 0 ? '+' : sp.acc < 0 ? '-' : '') };
      };
      groups.forEach((g, gi) => {
        if (g.tick > tick) rest(tick, g.tick);
        else if (g.tick < tick) return;
        barMark(g.tick);
        pushTempoUpTo(g.tick);
        g.notes.sort((a, b) => a.note - b.note);
        const n = g.notes[0];
        const chord = g.notes.length > 1;
        const slur = !chord && n.slur;
        const patch = n.patch ?? p.patch, vol = n.vol ?? p.vol, pan = n.pan ?? p.pan, q = n.q ?? p.q;
        if (patch !== st.patch) { out.push(`@${patch}`); st.patch = patch; }
        if (vol !== st.vol) { out.push(`v${vol}`); st.vol = vol; }
        if (pan !== st.pan) { out.push(`p${pan}`); st.pan = pan; }
        if (!slur && q !== st.q) { out.push(`q${fmtNum(q)}`); st.q = q; }
        let body;
        if (!chord) {
          const sp = spelled(n.note);
          setOct(sp.oct);
          body = sp.name;
        } else {
          // 和音: 一番低い音のオクターブにして、中では > で上げる (和音の中のオクターブ指定はその場限り)
          const sps = [...new Set(g.notes.map((x) => clamp(x.note, NOTE_MIN, NOTE_MAX)))].map(spelled);
          setOct(sps[0].oct);
          let o = sps[0].oct;
          body = "'";
          for (const sp of sps) {
            while (o < sp.oct) { body += '>'; o++; }
            body += sp.name;
          }
          body += "'";
        }
        const e = g.tick + g.len;
        const cs = cuts(g.tick, e);
        let s0 = g.tick;
        let tok = '';
        [...cs, e].forEach((c, ci) => {
          if (ci > 0) {
            barMark(s0);
            // ここでテンポが変わる (他に置けるパートがなかった) ときはタイを切って弾き直す
            if (ti < tempos.length && tempos[ti].tick <= s0) {
              const k = out.length - 1 - [...out].reverse().findIndex((x) => x !== '|');
              out[k] = out[k].replace(/&$/, '');
              pushTempoUpTo(s0);
            }
          }
          tok = body + lenTok(c - s0).join('&');
          if (c < e) tok += '&';
          out.push(tok);
          s0 = c;
        });
        const nx = groups[gi + 1];
        if (slur && nx && nx.tick === e && nx.notes.length === 1 && nx.notes[0].note !== n.note) out[out.length - 1] += '&';
        tick = e;
      });
    }
    if (padTo > tick) rest(tick, padTo);
    pushTempoUpTo(Infinity);
  }

  function mostCommonLen(p) {
    const cnt = new Map();
    for (const n of p.notes) if (LEN_TOKENS.has(n.len)) cnt.set(n.len, (cnt.get(n.len) || 0) + 1);
    let best = TPQ, bc = 0;
    for (const [l, c] of cnt) if (c > bc) { best = l; bc = c; }
    return best;
  }

  // ---------------------------------------------------------------- テンポ (tick ⇄ 秒)
  function tempoSegs() {
    const list = score.tempos.slice().sort((a, b) => a.tick - b.tick);
    if (!list.length || list[0].tick > 0) list.unshift({ tick: 0, bpm: 120 });
    const segs = [];
    for (const t of list) {
      if (segs.length && segs[segs.length - 1].tick === t.tick) segs.pop();
      const p = segs[segs.length - 1];
      const sec = p ? p.sec + (t.tick - p.tick) * p.spt : 0;
      segs.push({ tick: t.tick, sec, spt: 60 / (t.bpm * TPQ), bpm: t.bpm });
    }
    return segs;
  }
  function tickToSec(tick) {
    const segs = tempoSegs();
    let g = segs[0];
    for (const s of segs) if (s.tick <= tick) g = s;
    return g.sec + (tick - g.tick) * g.spt;
  }
  function secToTick(sec) {
    const segs = tempoSegs();
    let g = segs[0];
    for (const s of segs) if (s.sec <= sec) g = s;
    return g.tick + (sec - g.sec) / g.spt;
  }

  // ================================================================== 編集操作
  const snapshot = () => JSON.stringify({ score, cur, cursor });
  function pushUndo() {
    undoStack.push(snapshot());
    if (undoStack.length > 200) undoStack.shift();
    redoStack.length = 0;
  }
  function restore(json) {
    const o = JSON.parse(json);
    score = o.score;
    cur = clamp(o.cur, 0, score.parts.length - 1);
    cursor = o.cursor;
    sel = new Set();
  }
  function undo() {
    if (!undoStack.length) return;
    redoStack.push(snapshot());
    restore(undoStack.pop());
    changed();
  }
  function redo() {
    if (!redoStack.length) return;
    undoStack.push(snapshot());
    restore(redoStack.pop());
    changed();
  }

  // 編集後: 並べ直し・描画・MML への書き戻し
  let exportTimer = 0;
  function changed(opts = {}) {
    for (const p of score.parts) sortNotes(p);
    refreshParts();
    refreshInspector();
    updateStatus();
    updateSize();
    render();
    clearTimeout(exportTimer);
    if (opts.noExport) return;
    exportTimer = setTimeout(flushExport, 250);
  }
  let lastExported = null;
  function flushExport() {
    clearTimeout(exportTimer);
    exportTimer = 0;
    const text = exportMML(score);
    lastExported = text;
    App.setMML(text);
  }

  // 置いた音符 (placed) と重なる他の音符を消す・切り詰める。
  // メロディは「同じ時刻に始まる音 = 和音 (長さをそろえる)」の並び。join なら同じ時刻の音を残して和音にし、
  // そうでなければ置き換える。
  function resolveOverlaps(p, placed, join = true) {
    if (p.rhythm) {
      const keys = new Set(placed.map((n) => `${n.tick}:${n.drum}`));
      p.notes = p.notes.filter((n) => placed.includes(n) || !keys.has(`${n.tick}:${n.drum}`));
      return;
    }
    const set = new Set(placed);
    // 置いた音どうし: 同じ時刻は長さをそろえ、前の和音が次の和音に食い込むなら切り詰める
    const byTick = new Map();
    for (const n of placed) {
      if (!byTick.has(n.tick)) byTick.set(n.tick, []);
      byTick.get(n.tick).push(n);
    }
    const ticks = [...byTick.keys()].sort((a, b) => a - b);
    const spans = ticks.map((t) => {
      const ns = byTick.get(t);
      const len = Math.max(...ns.map((n) => n.len));
      for (const n of ns) n.len = len;
      return { s: t, e: t + len, ns };
    });
    for (let i = 0; i < spans.length - 1; i++) {
      if (spans[i].e > spans[i + 1].s) {
        spans[i].e = spans[i + 1].s;
        for (const n of spans[i].ns) n.len = spans[i].e - spans[i].s;
      }
    }
    // 同じ時刻・同じ高さの重複は 1 つにする
    const seen = new Set();
    let notes = p.notes.filter((n) => {
      if (!set.has(n)) return true;
      if (n.len <= 0) return false;
      const k = `${n.tick}:${n.note}`;
      if (seen.has(k)) return false;
      seen.add(k);
      return true;
    });
    for (const sp of spans) {
      if (sp.e <= sp.s) continue;
      const pitches = new Set(sp.ns.map((n) => n.note));
      const next = [];
      for (const n of notes) {
        if (set.has(n)) { next.push(n); continue; }
        const ns = n.tick, ne = n.tick + n.len;
        if (ne <= sp.s || ns >= sp.e) { next.push(n); continue; }
        if (ns === sp.s) {
          if (join && !pitches.has(n.note)) { n.len = sp.e - sp.s; next.push(n); }
          continue;
        }
        if (ns < sp.s) { n.len = sp.s - ns; next.push(n); } // 前から重なる音は切り詰める。範囲内で始まる音は消す
      }
      notes = next;
    }
    p.notes = notes;
  }

  // 範囲 [s, e) の音符を消す (休符入力)
  function clearRange(p, s, e) {
    const next = [];
    for (const n of p.notes) {
      const ns = n.tick, ne = n.tick + n.len;
      if (ne <= s || ns >= e) { next.push(n); continue; }
      if (p.rhythm) { if (ns < s) next.push(n); continue; }
      if (ns < s) { n.len = s - ns; next.push(n); }
    }
    p.notes = next;
  }

  // opts.join: 同じ時刻の音に重ねて和音にする (長さは既にある和音に合わせる)
  function insertNote(tick, value, opts = {}) {
    const p = score.parts[cur];
    let len = curLen();
    if (!p.rhythm && opts.join) {
      const mate = p.notes.find((m) => m.tick === tick);
      if (mate) len = mate.len;
    }
    const n = p.rhythm ? { tick, len, drum: value } : { tick, len, note: clamp(value, NOTE_MIN, NOTE_MAX) };
    if (!opts.noUndo) pushUndo();
    p.notes.push(n);
    resolveOverlaps(p, [n], !!opts.join);
    if (!p.notes.includes(n)) { // 同じ音が既にあった
      const same = p.notes.find((m) => m.tick === tick && (p.rhythm ? m.drum === value : m.note === n.note));
      sel = new Set(same ? [same] : []);
    } else sel = new Set([n]);
    if (!opts.keepCursor) cursor = tick + len;
    if (cursor > score.endTick) score.endTick = Math.ceil(cursor / barTicks()) * barTicks();
    preview(p, n);
    return n;
  }

  function preview(p, n) {
    if (p.rhythm) App.previewDrum(n.drum);
    else App.previewNote(n.patch ?? p.patch, n.note, 280, n.pan ?? p.pan);
  }

  function deleteSelection() {
    if (!sel.size) return false;
    pushUndo();
    const p = score.parts[cur];
    p.notes = p.notes.filter((n) => !sel.has(n));
    sel = new Set();
    changed();
    return true;
  }

  function transposeSel(semi) {
    const p = score.parts[cur];
    if (!sel.size || p.rhythm) return;
    pushUndo();
    for (const n of sel) n.note = clamp(n.note + semi, NOTE_MIN, NOTE_MAX);
    const first = [...sel][0];
    preview(p, first);
    changed();
  }

  function shiftSel(dt) {
    const p = score.parts[cur];
    if (!sel.size) return;
    const minTick = Math.min(...[...sel].map((n) => n.tick));
    if (minTick + dt < 0) dt = -minTick;
    if (!dt) return;
    pushUndo();
    for (const n of sel) n.tick += dt;
    resolveOverlaps(p, [...sel]);
    cursor = Math.max(0, cursor + dt);
    changed();
  }

  function setLenOfSel() {
    const p = score.parts[cur];
    if (!sel.size) return;
    pushUndo();
    const len = curLen();
    for (const n of sel) n.len = len;
    resolveOverlaps(p, [...sel]);
    const last = [...sel].reduce((a, b) => (b.tick > a.tick ? b : a));
    cursor = last.tick + last.len;
    changed();
  }

  function copySel(cut) {
    if (!sel.size) return;
    const p = score.parts[cur];
    const list = [...sel].sort((a, b) => a.tick - b.tick);
    const t0 = list[0].tick;
    clip = { rhythm: p.rhythm, notes: list.map((n) => ({ ...n, tick: n.tick - t0 })), span: Math.max(...list.map((n) => n.tick + n.len)) - t0 };
    if (cut) deleteSelection();
  }
  function paste() {
    const p = score.parts[cur];
    if (!clip || clip.rhythm !== p.rhythm) return;
    pushUndo();
    const added = clip.notes.map((n) => ({ ...n, tick: n.tick + cursor }));
    if (!p.rhythm) clearRange(p, cursor, cursor + clip.span);
    p.notes.push(...added);
    resolveOverlaps(p, added);
    sel = new Set(added);
    cursor += clip.span;
    if (cursor > score.endTick) score.endTick = Math.ceil(cursor / barTicks()) * barTicks();
    changed();
  }

  // ================================================================== 描画
  const LS = 7;               // 五線の間隔
  const STAFF_H = 104;        // 1 パートの高さ
  const STAFF_TOP = 42;       // 行の上端から第 5 線まで (上にパート名を出す)
  let GUTTER = 88;            // 左のパート名・音部記号・調号・拍子の幅 (調号の数で変わる)
  const HEADER = 26;          // 上の小節番号の帯
  const HEAD_OFF = 11;        // 拍の位置から符頭までのずれ
  const COL = {
    line: '#a3abb7', bar: '#7c8694', note: '#1a202c', other: '#4a5568', dim: '#718096', sel: '#0d9488', cursor: '#dd6b20',
    play: '#e53e3e', curRow: 'rgba(13, 148, 136, 0.05)', ghost: 'rgba(13, 148, 136, 0.55)', rest: '#4a5568',
    band: '#f3f5f8', bandLine: '#d5dae1',
  };
  const GLYPH_FONT = '"Segoe UI Symbol", "Noto Music", "Apple Symbols", "Bravura", serif';
  // 打楽器の五線上の位置 (ト音記号の第 1 線 = 0、1 つ上の間 = 1 …) と符頭の形
  const DRUM_POS = { B: 1, F: 2, L: 3, P: 4, S: 5, W: 5, M: 6, T: 7, Y: 8, H: 9, O: 9, C: 10, K: 11, U: 11, N: 12, G: 13, X: -1, Q: -2 };
  const DRUM_HEAD = { B: 'n', F: 'n', L: 'n', P: 'x', S: 'n', W: 'x', M: 'n', T: 'n', Y: 'x', H: 'x', O: 'xo', C: 'x', K: 'd', U: 't', N: 'x', G: 't', X: 'x', Q: 'd' };
  // 調号の位置 (ト音記号の五線上。ヘ音記号は 2 つ下)
  const SHARP_POS = [8, 5, 9, 6, 3, 7, 4];
  const FLAT_POS = [4, 7, 3, 6, 2, 5, 1];

  let canvas, ctx, scroller, inner;
  let ppt = 1;                // 1 tick あたりのピクセル
  let viewW = 0, viewH = 0, dpr = 1;
  let hover = null;           // 入力モードで置こうとしている位置 {row, tick, value}
  let rubber = null;          // 範囲選択の矩形
  let playTick = null;

  const xOf = (tick) => GUTTER + tick * ppt - scroller.scrollLeft;
  const rowTop = (row) => HEADER + row * STAFF_H - scroller.scrollTop;
  const staffBottom = (row) => rowTop(row) + STAFF_TOP + 4 * LS;
  const yOfPos = (row, pos) => staffBottom(row) - pos * (LS / 2);
  const curKey = () => score.key || 0;

  function clefOf(p) {
    if (p.rhythm) return 'perc';
    if (p.clef !== 'auto') return p.clef;
    if (!p.notes.length) return p.patch >= 32 && p.patch < 40 ? 'bass' : 'treble';
    const arr = p.notes.map((n) => n.note).sort((a, b) => a - b);
    return arr[arr.length >> 1] < 57 ? 'bass' : 'treble';
  }
  const clefRef = (clef) => (clef === 'bass' ? 18 : 30); // 第 1 線の音 (全音階番号): G2 / E4
  const naturalOf = (d) => (Math.floor(d / 7) + 1) * 12 + NATURAL_PC[((d % 7) + 7) % 7];
  // 全音階番号 d の音を、調号どおりの高さにする
  const keyedOf = (d) => naturalOf(d) + keyAccs(curKey())[((d % 7) + 7) % 7];
  const posOfNote = (p, n) => (p.rhythm ? DRUM_POS[DRUMS[n.drum]] : spell(n.note, curKey()).d - clefRef(clefOf(p)));

  function computeGutter() {
    GUTTER = 72 + Math.abs(curKey()) * 7 + 24;
  }

  function updateSize() {
    if (!scroller) return;
    computeGutter();
    const endBars = Math.ceil(songEnd() / barTicks()) + 4;
    // canvas (sticky) が表示領域ぶんの高さを占めるので、内側は表示領域より小さくしない
    inner.style.width = `${Math.max(scroller.clientWidth, GUTTER + endBars * barTicks() * ppt + 40)}px`;
    inner.style.height = `${Math.max(scroller.clientHeight, HEADER + score.parts.length * STAFF_H + 12)}px`;
    mapDirty = true;
  }

  function fitCanvas() {
    dpr = window.devicePixelRatio || 1;
    viewW = scroller.clientWidth;
    viewH = scroller.clientHeight;
    canvas.width = Math.max(1, Math.round(viewW * dpr));
    canvas.height = Math.max(1, Math.round(viewH * dpr));
    canvas.style.width = `${viewW}px`;
    canvas.style.height = `${viewH}px`;
    updateSize();
    render();
  }

  let renderQueued = false;
  function render() {
    if (renderQueued || !ctx) return;
    renderQueued = true;
    requestAnimationFrame(() => { renderQueued = false; draw(); });
  }

  // 音長 (tick) を音符の形に分解: [{ticks, type (1,2,4…), dots, tri}]
  const SHAPES = [];
  for (const type of [1, 2, 4, 8, 16, 32, 64]) {
    const t = WHOLE / type;
    SHAPES.push({ ticks: t, type, dots: 0, tri: false });
    if (type <= 32) SHAPES.push({ ticks: t * 1.5, type, dots: 1, tri: false });
    if (type >= 2 && type <= 32) SHAPES.push({ ticks: (t * 2) / 3, type, dots: 0, tri: true });
  }
  const SHAPE_EXACT = new Map(SHAPES.map((s) => [s.ticks, s]));
  const SHAPE_GREEDY = SHAPES.filter((s) => !s.tri).sort((a, b) => b.ticks - a.ticks);
  function shapesOf(ticks) {
    if (SHAPE_EXACT.has(ticks)) return [SHAPE_EXACT.get(ticks)];
    const out = [];
    let rem = ticks;
    while (rem >= 3 && out.length < 6) {
      const s = SHAPE_GREEDY.find((g) => g.ticks <= rem);
      if (!s) break;
      out.push(s);
      rem -= s.ticks;
    }
    if (!out.length) out.push(SHAPE_EXACT.get(3));
    return out;
  }

  function draw() {
    const c = ctx;
    c.setTransform(dpr, 0, 0, dpr, 0, 0);
    c.clearRect(0, 0, viewW, viewH);
    c.fillStyle = '#ffffff';
    c.fillRect(0, 0, viewW, viewH);
    const bar = barTicks();
    const t0 = Math.max(0, (scroller.scrollLeft - 20) / ppt);
    const t1 = (scroller.scrollLeft + viewW) / ppt + 1;
    const end = songEnd();
    const firstRow = Math.max(0, Math.floor((scroller.scrollTop - HEADER) / STAFF_H));
    const lastRow = Math.min(score.parts.length - 1, Math.floor((scroller.scrollTop + viewH) / STAFF_H));

    c.save();
    c.beginPath();
    c.rect(GUTTER, HEADER, viewW - GUTTER, viewH - HEADER);
    c.clip();
    for (let r = firstRow; r <= lastRow; r++) drawPartRow(c, r, t0, t1, bar, end);
    // カーソル・再生位置
    if (score.parts[cur]) {
      const x = xOf(cursor) + HEAD_OFF - 7;
      const y = rowTop(cur) + 28;
      c.fillStyle = 'rgba(221, 107, 32, 0.10)';
      c.fillRect(x, y, Math.max(3, curLen() * ppt), STAFF_H - 32);
      c.fillStyle = COL.cursor;
      c.fillRect(x, y, 2, STAFF_H - 32);
    }
    if (playTick != null) {
      const x = xOf(playTick) + HEAD_OFF - 6;
      c.fillStyle = COL.play;
      c.fillRect(x, HEADER, 2, viewH);
    }
    if (rubber) {
      c.strokeStyle = COL.sel;
      c.fillStyle = 'rgba(13, 148, 136, 0.1)';
      const x = Math.min(rubber.x0, rubber.x1), y = Math.min(rubber.y0, rubber.y1);
      c.fillRect(x, y, Math.abs(rubber.x1 - rubber.x0), Math.abs(rubber.y1 - rubber.y0));
      c.strokeRect(x + 0.5, y + 0.5, Math.abs(rubber.x1 - rubber.x0), Math.abs(rubber.y1 - rubber.y0));
    }
    c.restore();

    // 上の帯: 小節番号・テンポ
    c.fillStyle = COL.band;
    c.fillRect(0, 0, viewW, HEADER);
    c.save();
    c.beginPath();
    c.rect(GUTTER, 0, viewW - GUTTER, HEADER);
    c.clip();
    c.font = 'bold 13px ui-monospace, Consolas, monospace';
    c.textBaseline = 'middle';
    const every = bar * ppt < 22 ? 8 : bar * ppt < 44 ? 4 : bar * ppt < 64 ? 2 : 1;
    for (let b = Math.floor(t0 / bar); b * bar < t1; b++) {
      if (b % every) continue;
      c.fillStyle = b * bar < end ? '#3c4552' : '#b8bfca';
      c.fillText(String(b + 1), xOf(b * bar) + 4, HEADER / 2 + 1);
    }
    c.fillStyle = COL.cursor;
    for (const tp of score.tempos) {
      if (tp.tick < t0 - 200 || tp.tick > t1) continue;
      c.fillText(`♩=${fmtNum(tp.bpm)}`, xOf(tp.tick) + 34, HEADER / 2 + 1);
    }
    if (playTick != null) {
      c.fillStyle = COL.play;
      c.fillRect(xOf(playTick) + HEAD_OFF - 6, 0, 2, HEADER);
    }
    c.restore();

    // 左の帯: パート名・音部記号・調号・拍子
    c.fillStyle = '#fafbfc';
    c.fillRect(0, HEADER, GUTTER, viewH - HEADER);
    c.save();
    c.beginPath();
    c.rect(0, HEADER, GUTTER, viewH - HEADER);
    c.clip();
    for (let r = firstRow; r <= lastRow; r++) drawGutter(c, r);
    c.restore();
    c.fillStyle = COL.bandLine;
    c.fillRect(GUTTER - 1, 0, 1, viewH);
    c.fillRect(0, HEADER - 1, viewW, 1);
    // パート名 (五線の上。楽譜の側へはみ出してよい)
    c.save();
    c.beginPath();
    c.rect(0, HEADER, viewW, viewH - HEADER);
    c.clip();
    for (let r = firstRow; r <= lastRow; r++) drawPartLabel(c, r);
    c.restore();
    drawMaps();
  }

  function drawGutter(c, r) {
    const p = score.parts[r];
    const top = rowTop(r);
    if (r === cur) { c.fillStyle = 'rgba(13, 148, 136, 0.10)'; c.fillRect(0, top, GUTTER, STAFF_H); }
    // 五線 (左端)
    const sb = staffBottom(r);
    c.fillStyle = COL.line;
    for (let i = 0; i < 5; i++) c.fillRect(40, sb - i * LS, GUTTER - 40, 1);
    c.fillRect(40, sb - 4 * LS, 1, 4 * LS + 1);
    const clef = clefOf(p);
    c.fillStyle = COL.note;
    if (clef === 'perc') {
      c.fillRect(52, sb - 3 * LS, 3, 2 * LS);
      c.fillRect(58, sb - 3 * LS, 3, 2 * LS);
    } else {
      c.textBaseline = 'alphabetic';
      c.textAlign = 'center';
      if (clef === 'treble') {
        c.font = `${LS * 6.2}px ${GLYPH_FONT}`;
        c.fillText('\u{1D11E}', 56, sb + LS * 0.95);
      } else {
        c.font = `${LS * 4.4}px ${GLYPH_FONT}`;
        c.fillText('\u{1D122}', 56, sb - LS * 0.95);
      }
      // 調号
      const k = curKey();
      const shift = clef === 'bass' ? -2 : 0;
      c.font = `${LS * 2.3}px ${GLYPH_FONT}`;
      c.textBaseline = 'middle';
      for (let i = 0; i < Math.abs(k); i++) {
        const pos = (k > 0 ? SHARP_POS[i] : FLAT_POS[i]) + shift;
        c.fillText(k > 0 ? '♯' : '♭', 74 + i * 7, sb - pos * (LS / 2) + (k > 0 ? 0.5 : -2));
      }
    }
    // 拍子記号
    const tx = 72 + Math.abs(clef === 'perc' ? 0 : curKey()) * 7 + 10;
    c.textAlign = 'center';
    c.textBaseline = 'middle';
    c.font = `bold ${LS * 2.2}px Georgia, "Times New Roman", serif`;
    c.fillStyle = COL.note;
    c.fillText(String(score.meter[0]), tx, sb - 3 * LS);
    c.fillText(String(score.meter[1]), tx, sb - 1 * LS);
    c.textAlign = 'left';
  }

  // ================================================================== ミニマップ
  // 横: 曲全体 (全パートの音の並び)。縦: パートの一覧。どちらも今見えている範囲を枠で示し、クリック・ドラッグでそこへ移動する。
  const maps = { h: null, v: null };
  let mapDirty = true;
  const darker = (col, l = 38) => col.replace(/\d+%\)$/, `${l}%)`);

  function setupMap(id, kind) {
    const cv = $(id);
    const m = { kind, cv, ctx: cv.getContext('2d'), base: document.createElement('canvas'), w: 0, h: 0, dpr: 1 };
    maps[kind] = m;
    const apply = (e) => {
      const r = cv.getBoundingClientRect();
      if (kind === 'h') {
        const f = clamp((e.clientX - r.left) / r.width, 0, 1);
        scroller.scrollLeft = f * inner.offsetWidth - scroller.clientWidth / 2;
      } else {
        const f = clamp((e.clientY - r.top) / r.height, 0, 1);
        scroller.scrollTop = f * inner.offsetHeight - scroller.clientHeight / 2;
      }
    };
    cv.addEventListener('pointerdown', (e) => {
      if (e.button !== 0) return;
      e.preventDefault();
      cv.setPointerCapture(e.pointerId);
      apply(e);
    });
    cv.addEventListener('pointermove', (e) => { if (cv.hasPointerCapture(e.pointerId)) apply(e); });
    cv.addEventListener('wheel', (e) => { // ミニマップ上のホイールは楽譜をスクロール
      e.preventDefault();
      if (kind === 'h') scroller.scrollLeft += (e.deltaY || e.deltaX) * 4;
      else scroller.scrollTop += e.deltaY * 2;
    }, { passive: false });
    new ResizeObserver(() => { mapDirty = true; render(); }).observe(cv.parentElement);
  }

  function fitMap(m) {
    const w = m.cv.parentElement.clientWidth, h = m.cv.parentElement.clientHeight;
    const d = window.devicePixelRatio || 1;
    if (w === m.w && h === m.h && d === m.dpr) return;
    m.w = w; m.h = h; m.dpr = d;
    for (const cv of [m.cv, m.base]) { cv.width = Math.max(1, Math.round(w * d)); cv.height = Math.max(1, Math.round(h * d)); }
  }

  // 音の高さの範囲 (パートごと)
  function pitchRange(p) {
    if (p.rhythm || !p.notes.length) return [0, 1];
    let lo = 127, hi = 0;
    for (const n of p.notes) { if (n.note < lo) lo = n.note; if (n.note > hi) hi = n.note; }
    return [lo - 1, hi + 1];
  }
  // パートの音を (x0..x1, y0..y1) の帯に小さく描く
  function drawMiniNotes(c, p, x0, x1, y0, y1, xOfTick, color) {
    const [lo, hi] = pitchRange(p);
    const span = Math.max(1, hi - lo);
    const nh = clamp((y1 - y0) / span, 1, 3);
    c.fillStyle = color;
    for (const n of p.notes) {
      const xa = xOfTick(n.tick), xb = xOfTick(n.tick + n.len);
      if (xb < x0 || xa > x1) continue;
      const y = p.rhythm
        ? y0 + (y1 - y0) * (1 - (DRUM_POS[DRUMS[n.drum]] + 3) / 17)
        : y0 + (y1 - y0) * (1 - (n.note - lo) / span);
      c.fillRect(xa, y - nh / 2, Math.max(1, xb - xa - 0.5), nh);
    }
  }

  function drawMapBases() {
    const parts = score.parts;
    const contentW = inner.offsetWidth, contentH = inner.offsetHeight;
    const bar = barTicks();
    // --- 横
    let m = maps.h;
    fitMap(m);
    let c = m.base.getContext('2d');
    c.setTransform(m.dpr, 0, 0, m.dpr, 0, 0);
    c.fillStyle = '#ffffff';
    c.fillRect(0, 0, m.w, m.h);
    const hx = (tick) => ((GUTTER + tick * ppt) / contentW) * m.w;
    const barW = hx(bar) - hx(0);
    const step = barW >= 4 ? 1 : barW >= 1 ? 4 : 16;
    const lastTick = (contentW - GUTTER) / ppt;
    for (let b = 0; b * bar <= lastTick; b += step) {
      c.fillStyle = b % (step * 4) === 0 ? '#d5dae1' : '#edf0f3';
      c.fillRect(Math.round(hx(b * bar)), 0, 1, m.h);
    }
    const n = Math.max(1, parts.length);
    const band = (m.h - 4) / n;
    parts.forEach((p, r) => {
      const y0 = 2 + r * band;
      const col = App.trackColor(p.name);
      if (band >= 4) { c.fillStyle = 'rgba(0, 0, 0, 0.025)'; if (r % 2) c.fillRect(0, y0, m.w, band); }
      drawMiniNotes(c, p, 0, m.w, y0 + Math.min(1.5, band * 0.15), y0 + band - Math.min(1.5, band * 0.15), hx, darker(col, 42));
    });
    // --- 縦
    m = maps.v;
    fitMap(m);
    c = m.base.getContext('2d');
    c.setTransform(m.dpr, 0, 0, m.dpr, 0, 0);
    c.fillStyle = '#fafbfc';
    c.fillRect(0, 0, m.w, m.h);
    const vy = (py) => (py / contentH) * m.h;
    const endT = Math.max(bar, Math.ceil(songEnd() / bar) * bar);
    parts.forEach((p, r) => {
      const y0 = vy(HEADER + r * STAFF_H), y1 = vy(HEADER + (r + 1) * STAFF_H);
      const hgt = y1 - y0;
      const col = App.trackColor(p.name);
      c.fillStyle = '#ffffff';
      c.fillRect(0, y0, m.w, hgt);
      c.fillStyle = col;
      c.fillRect(0, y0, 5, Math.max(1, hgt - 1));
      c.fillStyle = 'rgba(0, 0, 0, 0.08)';
      c.fillRect(0, y1 - 1, m.w, 1);
      // 音の並び (横は曲全体)
      const top = hgt >= 30 ? y0 + 18 : y0 + 2;
      if (y1 - 3 > top) drawMiniNotes(c, p, 8, m.w - 3, top, y1 - 3, (t) => 8 + (t / endT) * (m.w - 11), darker(col, 50));
      // 名前とアイコン
      if (hgt >= 13) {
        const fs = clamp(Math.floor(hgt * 0.55), 9, 12);
        c.font = `bold ${fs}px system-ui, sans-serif`;
        c.textBaseline = 'middle';
        c.textAlign = 'left';
        const ty = hgt >= 30 ? y0 + 9 : y0 + hgt / 2;
        c.fillStyle = 'rgba(255, 255, 255, 0.85)';
        c.fillRect(7, ty - fs / 2 - 1, Math.min(m.w - 8, c.measureText(p.name).width + (m.w >= 80 ? 22 : 4)), fs + 2);
        c.fillStyle = '#1f2933';
        c.fillText(p.name, 8, ty + 0.5);
        if (m.w >= 80) FMIcons.draw(c, p.rhythm ? 'kit' : p.patch, 10 + c.measureText(p.name).width + 2, ty - 7, 14, '#4a5568');
      }
    });
    mapDirty = false;
  }

  function drawMaps() {
    if (!maps.h || !maps.v || !inner) return;
    fitMap(maps.h);
    fitMap(maps.v);
    if (mapDirty) drawMapBases();
    const contentW = inner.offsetWidth, contentH = inner.offsetHeight;
    const parts = score.parts;
    // --- 横
    let m = maps.h, c = m.ctx;
    c.setTransform(1, 0, 0, 1, 0, 0);
    c.drawImage(m.base, 0, 0);
    c.setTransform(m.dpr, 0, 0, m.dpr, 0, 0);
    let x0 = (scroller.scrollLeft / contentW) * m.w;
    let w = Math.max(6, (scroller.clientWidth / contentW) * m.w);
    const band = (m.h - 4) / Math.max(1, parts.length);
    const firstRow = clamp(Math.floor((scroller.scrollTop) / STAFF_H), 0, Math.max(0, parts.length - 1));
    const lastRow = clamp(Math.floor((scroller.scrollTop + scroller.clientHeight - HEADER) / STAFF_H), firstRow, Math.max(0, parts.length - 1));
    c.fillStyle = 'rgba(31, 41, 51, 0.10)'; // 見えていない部分を少し暗く
    c.fillRect(0, 0, x0, m.h);
    c.fillRect(x0 + w, 0, m.w, m.h);
    c.fillStyle = 'rgba(13, 148, 136, 0.10)';
    c.fillRect(x0, 2 + firstRow * band, w, (lastRow - firstRow + 1) * band);
    c.strokeStyle = COL.sel;
    c.lineWidth = 2;
    c.strokeRect(x0 + 1, 1, w - 2, m.h - 2);
    if (playTick != null) {
      c.fillStyle = COL.play;
      c.fillRect(((GUTTER + playTick * ppt) / contentW) * m.w - 1, 0, 2, m.h);
    }
    // --- 縦
    m = maps.v; c = m.ctx;
    c.setTransform(1, 0, 0, 1, 0, 0);
    c.drawImage(m.base, 0, 0);
    c.setTransform(m.dpr, 0, 0, m.dpr, 0, 0);
    if (parts[cur]) {
      const y0 = (HEADER + cur * STAFF_H) / contentH * m.h, hgt = STAFF_H / contentH * m.h;
      c.fillStyle = 'rgba(13, 148, 136, 0.12)';
      c.fillRect(5, y0, m.w - 5, hgt - 1);
    }
    const y0 = (scroller.scrollTop / contentH) * m.h;
    const hh = Math.max(6, (scroller.clientHeight / contentH) * m.h);
    c.fillStyle = 'rgba(31, 41, 51, 0.10)';
    c.fillRect(0, 0, m.w, y0);
    c.fillRect(0, y0 + hh, m.w, m.h);
    c.strokeStyle = COL.sel;
    c.lineWidth = 2;
    c.strokeRect(1, y0 + 1, m.w - 2, hh - 2);
  }

  // パートの見出し: [トラック名] アイコン @番号 音色名
  function drawPartLabel(c, r) {
    const p = score.parts[r];
    const top = rowTop(r);
    const y = top + 4, h = 25;
    c.font = 'bold 13px system-ui, sans-serif';
    const label = p.rhythm ? 'ドラム' : `@${p.patch}  ${App.patchName(p.patch)}`;
    const chipW = Math.max(28, c.measureText(p.name).width + 12);
    c.font = '13px system-ui, sans-serif';
    const textW = c.measureText(label).width;
    const w = chipW + 8 + (h - 4) + 7 + textW + 10;
    c.fillStyle = r === cur ? 'rgba(227, 244, 242, 0.92)' : 'rgba(255, 255, 255, 0.88)';
    roundRect(c, 4, y, w, h, 6);
    c.fill();
    c.strokeStyle = r === cur ? 'rgba(13, 148, 136, 0.5)' : 'rgba(0, 0, 0, 0.10)';
    c.lineWidth = 1;
    roundRect(c, 4.5, y + 0.5, w - 1, h - 1, 6);
    c.stroke();
    const color = App.trackColor(p.name);
    c.fillStyle = color;
    roundRect(c, 7, y + 3, chipW, h - 6, 4);
    c.fill();
    c.fillStyle = '#0e1117';
    c.font = 'bold 13px system-ui, sans-serif';
    c.textAlign = 'center';
    c.textBaseline = 'middle';
    c.fillText(p.name, 7 + chipW / 2, y + h / 2 + 0.5);
    const ix = 7 + chipW + 8;
    FMIcons.draw(c, p.rhythm ? 'kit' : p.patch, ix, y + 2, h - 4, '#2d3748');
    c.textAlign = 'left';
    c.fillStyle = '#2d3748';
    c.font = '13px system-ui, sans-serif';
    c.fillText(label, ix + (h - 4) + 7, y + h / 2 + 0.5);
  }
  function roundRect(c, x, y, w, h, rad) {
    c.beginPath();
    c.moveTo(x + rad, y);
    c.arcTo(x + w, y, x + w, y + h, rad);
    c.arcTo(x + w, y + h, x, y + h, rad);
    c.arcTo(x, y + h, x, y, rad);
    c.arcTo(x, y, x + w, y, rad);
    c.closePath();
  }

  function drawPartRow(c, r, t0, t1, bar, end) {
    const p = score.parts[r];
    const top = rowTop(r);
    const sb = staffBottom(r);
    const isCur = r === cur;
    if (isCur) { c.fillStyle = COL.curRow; c.fillRect(GUTTER, top, viewW, STAFF_H); }
    // 五線
    const xEnd = Math.min(viewW, xOf(Math.ceil(end / bar) * bar));
    c.fillStyle = COL.line;
    for (let i = 0; i < 5; i++) c.fillRect(GUTTER, sb - i * LS, Math.max(0, xEnd - GUTTER), 1);
    c.fillStyle = 'rgba(163, 171, 183, 0.35)';
    for (let i = 0; i < 5; i++) c.fillRect(Math.max(GUTTER, xEnd), sb - i * LS, viewW, 1);
    // 区切り線
    c.fillStyle = 'rgba(0, 0, 0, 0.07)';
    c.fillRect(GUTTER, top + STAFF_H - 1, viewW, 1);

    const notes = p.notes;
    // t0 より前から鳴っている音符も拾う
    let j = lowerBound(notes, Math.floor(t0 / bar) * bar - WHOLE * 4);
    const firstBar = Math.floor(t0 / bar);
    for (let b = firstBar; b * bar < t1; b++) {
      const b0 = b * bar, b1 = b0 + bar;
      // 小節線
      c.fillStyle = COL.bar;
      if (b0 > 0) c.fillRect(Math.round(xOf(b0)), sb - 4 * LS, 1, 4 * LS + 1);
      if (b0 >= end && !notes.some((n) => n.tick >= b0 && n.tick < b1)) continue;
      while (j < notes.length && notes[j].tick + notes[j].len <= b0) j++;
      const inBar = [];
      for (let k = j; k < notes.length && notes[k].tick < b1; k++) if (notes[k].tick + notes[k].len > b0) inBar.push(notes[k]);
      const items = p.rhythm ? drumItems(p, inBar, b0, b1, isCur) : melodyItems(p, inBar, b0, b1, isCur);
      drawItems(c, r, items, b0, b1, p.rhythm);
    }
    // 曲の終わりの終止線
    if (end > 0) {
      const xe = xOf(Math.ceil(end / bar) * bar);
      c.fillStyle = COL.note;
      c.fillRect(Math.round(xe) - 4, sb - 4 * LS, 1, 4 * LS + 1);
      c.fillRect(Math.round(xe) - 1, sb - 4 * LS, 3, 4 * LS + 1);
    }
    // 入力位置の予告 (半透明の符頭)
    if (hover && hover.row === r && mode === 'input' && !drag) {
      const pos = p.rhythm ? DRUM_POS[DRUMS[hover.value]] : spell(hover.value, curKey()).d - clefRef(clefOf(p));
      const x = xOf(hover.tick) + HEAD_OFF;
      const y = yOfPos(r, pos);
      ledger(c, x, r, pos, pos, COL.ghost);
      c.fillStyle = COL.ghost;
      c.strokeStyle = COL.ghost;
      if (p.rhythm) drumHead(c, x, y, DRUM_HEAD[DRUMS[hover.value]], COL.ghost);
      else noteHead(c, x, y, baseLen >= 96 ? 'hollow' : 'filled');
      c.font = '10px system-ui, sans-serif';
      c.textBaseline = 'middle';
      c.fillText(p.rhythm ? App.DRUM_JA[hover.value] : noteLabel(hover.value) + (hover.join ? ' (和音)' : ''), x + 9, y - 8);
    }
  }

  function lowerBound(notes, tick) {
    let lo = 0, hi = notes.length;
    while (lo < hi) { const m = (lo + hi) >> 1; if (notes[m].tick < tick) lo = m + 1; else hi = m; }
    return lo;
  }

  const headColor = (n, isCur) => (sel.has(n) && isCur ? COL.sel : isCur ? COL.note : COL.other);

  // 1 小節分の描画要素を作る: {rest: true, s, e} / {t, sh, heads:[{pos, kind, color, acc, n}], tieIn, tieOut, tieTo}
  function melodyItems(p, inBar, b0, b1, isCur) {
    const ref = clefRef(clefOf(p));
    const k = curKey();
    const ka = keyAccs(k);
    const accState = new Map(); // 全音階番号 → この小節で今効いている変化
    const items = [];
    const groups = [];
    for (const n of inBar) {
      const g = groups[groups.length - 1];
      if (g && g.tick === n.tick) { g.notes.push(n); g.len = Math.max(g.len, n.len); }
      else groups.push({ tick: n.tick, len: n.len, notes: [n] });
    }
    let pos0 = b0;
    for (const g of groups) {
      const s = Math.max(g.tick, b0), e = Math.min(g.tick + g.len, b1);
      if (s < pos0) continue;
      if (s > pos0) items.push({ rest: true, s: pos0, e: s });
      const heads = g.notes.map((n) => {
        const sp = spell(n.note, k);
        let acc = null;
        if (n.tick >= b0) {
          const prev = accState.has(sp.d) ? accState.get(sp.d) : ka[((sp.d % 7) + 7) % 7];
          if (sp.acc !== prev) acc = sp.acc > 0 ? '♯' : sp.acc < 0 ? '♭' : '♮';
          accState.set(sp.d, sp.acc);
        }
        return { pos: sp.d - ref, kind: 'n', color: headColor(n, isCur), acc, n };
      });
      const shapes = shapesOf(e - s);
      let t = s;
      shapes.forEach((sh, si) => {
        const last = si === shapes.length - 1;
        items.push({
          t, sh, heads: heads.map((h) => ({ ...h, acc: si === 0 ? h.acc : null })),
          tieIn: si === 0 && g.tick < b0, tieOut: !last || g.tick + g.len > b1,
          tieTo: last ? null : t + sh.ticks, color: isCur ? COL.note : COL.other,
        });
        t += sh.ticks;
      });
      pos0 = e;
    }
    if (pos0 < b1) items.push({ rest: true, s: pos0, e: b1 });
    return items;
  }

  function drumItems(p, inBar, b0, b1, isCur) {
    const groups = [];
    for (const n of inBar) {
      if (n.tick < b0) continue;
      const g = groups[groups.length - 1];
      if (g && g.tick === n.tick) g.hits.push(n);
      else groups.push({ tick: n.tick, hits: [n] });
    }
    const items = [];
    let pos0 = b0;
    groups.forEach((g, gi) => {
      if (g.tick < pos0) return;
      if (g.tick > pos0) items.push({ rest: true, s: pos0, e: g.tick });
      const next = gi + 1 < groups.length ? groups[gi + 1].tick : b1;
      const len = Math.min(Math.max(...g.hits.map((h) => h.len)), next - g.tick, b1 - g.tick);
      const sh = shapesOf(len)[0];
      items.push({
        t: g.tick, sh, color: isCur ? COL.note : COL.other, stemUp: true,
        heads: g.hits.map((h) => ({ pos: DRUM_POS[DRUMS[h.drum]], kind: DRUM_HEAD[DRUMS[h.drum]], color: headColor(h, isCur), acc: null, n: h })),
      });
      pos0 = g.tick + sh.ticks;
    });
    if (pos0 < b1) items.push({ rest: true, s: pos0, e: b1 });
    return items;
  }

  // 連桁でつなぐ単位 (拍)
  function beamUnit() {
    const [n, d] = score.meter;
    if (d === 8 && n % 3 === 0 && n > 3) return TPQ * 1.5; // 6/8 などは付点 4 分ごと
    if (d === 8) return barTicks();
    if (d === 16) return TPQ;
    return TPQ;
  }

  function drawItems(c, r, items, b0, b1, rhythm) {
    if (items.length === 1 && items[0].rest && items[0].s === b0 && items[0].e === b1) { // 小節全体の休符
      c.fillStyle = COL.rest;
      c.fillRect((xOf(b0) + xOf(b1)) / 2 - 5, yOfPos(r, 6), 10, LS / 2);
      return;
    }
    // 連桁のグループを作る
    const unit = beamUnit();
    const groups = [];
    let curG = null;
    for (const it of items) {
      if (it.rest || it.sh.type < 8) { curG = null; continue; }
      const beat = Math.floor((it.t - b0) / unit);
      if (curG && curG.beat === beat && curG.tri === it.sh.tri) {
        curG.items.push(it);
        curG.span += it.sh.ticks;
      } else {
        curG = { beat, tri: it.sh.tri, items: [it], span: it.sh.ticks };
        groups.push(curG);
      }
    }
    for (const g of groups) if (g.items.length > 1) for (const it of g.items) it.beam = g;

    // 符頭の向き (符尾の向き) を決める
    const mid = (it) => (Math.min(...it.heads.map((h) => h.pos)) + Math.max(...it.heads.map((h) => h.pos))) / 2;
    for (const g of groups) {
      if (g.items.length < 2) continue;
      const avg = g.items.reduce((a, it) => a + mid(it), 0) / g.items.length;
      g.up = rhythm ? true : avg < 4;
    }
    for (const it of items) {
      if (it.rest) continue;
      it.up = it.beam ? it.beam.up : it.stemUp != null ? it.stemUp : mid(it) < 4;
    }
    // 符頭・休符を描く
    for (const it of items) {
      if (it.rest) { drawRests(c, r, it.s, it.e); continue; }
      drawChord(c, r, it, b1);
    }
    // 連桁
    for (const g of groups) if (g.items.length > 1) drawBeam(c, r, g);
  }

  // 和音 (または単音) の符頭・臨時記号・加線・付点・タイ・符尾 (連桁でなければ旗も)
  function drawChord(c, r, it, b1) {
    const x = xOf(it.t) + HEAD_OFF;
    const sh = it.sh;
    const hs = it.heads.slice().sort((a, b) => a.pos - b.pos);
    // 2 度でぶつかる符頭を符尾の反対側にずらす
    for (const h of hs) h.dx = 0;
    if (it.up) {
      for (let i = 1; i < hs.length; i++) if (hs[i].pos - hs[i - 1].pos === 1 && !hs[i - 1].dx) hs[i].dx = 8.6;
    } else {
      for (let i = hs.length - 2; i >= 0; i--) if (hs[i + 1].pos - hs[i].pos === 1 && !hs[i + 1].dx) hs[i].dx = -8.6;
    }
    const minPos = hs[0].pos, maxPos = hs[hs.length - 1].pos;
    ledger(c, x, r, minPos, maxPos, COL.bar, hs.some((h) => h.dx > 0), hs.some((h) => h.dx < 0));
    const hollow = sh.type <= 2;
    for (const h of hs) {
      const y = yOfPos(r, h.pos);
      c.fillStyle = h.color;
      c.strokeStyle = h.color;
      if (h.kind === 'n') noteHead(c, x + h.dx, y, sh.type === 1 ? 'whole' : hollow ? 'hollow' : 'filled');
      else drumHead(c, x + h.dx, y, h.kind, h.color, hollow);
      if (sh.dots) dot(c, x + 8.5 + Math.max(0, ...hs.map((q) => q.dx)), y - (((h.pos % 2) + 2) % 2 === 0 ? LS / 2 : 0), h.color);
    }
    // 臨時記号 (近いものは列をずらす)
    const accs = hs.filter((h) => h.acc).reverse();
    const cols = [];
    const leftMost = Math.min(0, ...hs.map((h) => h.dx));
    c.font = `${LS * 2.2}px ${GLYPH_FONT}`;
    c.textAlign = 'right';
    c.textBaseline = 'middle';
    for (const h of accs) {
      let ci = 0;
      while (cols[ci] && cols[ci].some((q) => Math.abs(q - h.pos) < 6)) ci++;
      (cols[ci] = cols[ci] || []).push(h.pos);
      c.fillStyle = h.color;
      const ax = x - 5.5 + leftMost - ci * 8;
      if (h.acc === '♮') natural(c, ax, yOfPos(r, h.pos), h.color);
      else c.fillText(h.acc, ax, yOfPos(r, h.pos) + (h.acc === '♭' ? -1.5 : 0.5));
    }
    c.textAlign = 'left';
    // タイ
    if (!it.rest && it.tieOut) {
      const x2 = it.tieTo != null ? xOf(it.tieTo) + HEAD_OFF : xOf(b1) + 4;
      for (const h of hs) tie(c, x, x2, yOfPos(r, h.pos), h.pos, h.color, it.up);
    }
    if (it.tieIn) for (const h of hs) tie(c, xOf(Math.max(0, it.t - 1)) - 6, x, yOfPos(r, h.pos), h.pos, h.color, it.up);
    // 符尾
    it.stemX = it.up ? x + 3.9 : x - 4.3;
    it.yFar = yOfPos(r, it.up ? minPos : maxPos);   // 符尾の根元 (連桁から遠い符頭)
    it.yNear = yOfPos(r, it.up ? maxPos : minPos);  // 連桁に近い符頭
    if (sh.type >= 2 && !it.beam) {
      c.fillStyle = it.color;
      const y2 = it.up ? it.yNear - 3.5 * LS : it.yNear + 3.5 * LS;
      c.fillRect(it.stemX, Math.min(it.yFar, y2), 1.2, Math.abs(y2 - it.yFar));
      flags(c, it.stemX + 0.6, y2, sh.type, it.up ? 1 : -1, it.color);
      if (sh.tri) tri(c, x, it.up ? y2 - 7 : y2 + 8, it.color);
    }
  }

  function drawBeam(c, r, g) {
    const its = g.items;
    const up = g.up;
    const dir = up ? -1 : 1;
    const first = its[0], last = its[its.length - 1];
    const x0 = first.stemX, x1 = last.stemX;
    let ya = first.yNear + dir * 3.3 * LS, yb = last.yNear + dir * 3.3 * LS;
    // 傾きは最大でも線 1 本分
    const maxRise = LS;
    if (Math.abs(yb - ya) > maxRise) yb = ya + Math.sign(yb - ya) * maxRise;
    const lineY = (x) => (x1 === x0 ? ya : ya + ((yb - ya) * (x - x0)) / (x1 - x0));
    // どの符尾も短くなりすぎないように全体をずらす
    let shift = 0;
    for (const it of its) {
      const need = it.yNear + dir * 2.6 * LS;
      const y = lineY(it.stemX);
      shift = up ? Math.min(shift, need - y) : Math.max(shift, need - y);
    }
    const Y = (x) => lineY(x) + shift;
    c.fillStyle = first.color;
    for (const it of its) {
      const y = Y(it.stemX);
      c.fillRect(it.stemX, Math.min(it.yFar, y), 1.2, Math.abs(y - it.yFar));
    }
    const TH = 3.2, GAP = 5;
    const bar = (xa, xb, level) => {
      const off = -dir * level * GAP;
      const ya2 = Y(xa) + off, yb2 = Y(xb) + off;
      c.beginPath();
      c.moveTo(xa, ya2);
      c.lineTo(xb + 1.2, yb2);
      c.lineTo(xb + 1.2, yb2 - dir * TH);
      c.lineTo(xa, ya2 - dir * TH);
      c.closePath();
      c.fill();
    };
    bar(x0, x1, 0);
    const levels = (it) => Math.max(1, Math.log2(it.sh.type) - 2);
    const maxL = Math.max(...its.map(levels));
    for (let L = 2; L <= maxL; L++) {
      for (let i = 0; i < its.length; i++) {
        if (levels(its[i]) < L) continue;
        if (i + 1 < its.length && levels(its[i + 1]) >= L) { bar(its[i].stemX, its[i + 1].stemX, L - 1); continue; }
        if (i > 0 && levels(its[i - 1]) >= L) continue;
        // 部分連桁
        if (i === 0) bar(its[i].stemX, its[i].stemX + 7, L - 1);
        else bar(its[i].stemX - 7, its[i].stemX, L - 1);
      }
    }
    if (g.tri) tri(c, (x0 + x1) / 2, Y((x0 + x1) / 2) + (up ? -8 : 9), first.color);
  }

  function drawRests(c, r, s, e) {
    let t = s;
    for (const sh of shapesOf(e - s)) {
      restGlyph(c, xOf(t) + HEAD_OFF - 3, r, sh);
      t += sh.ticks;
    }
  }

  function restGlyph(c, x, r, sh) {
    const ymid = yOfPos(r, 4);
    c.fillStyle = COL.rest;
    c.strokeStyle = COL.rest;
    c.lineWidth = 1.6;
    if (sh.type === 1) c.fillRect(x - 1, yOfPos(r, 6), 9, LS / 2);
    else if (sh.type === 2) c.fillRect(x - 1, ymid - LS / 2, 9, LS / 2);
    else if (sh.type === 4) {
      c.beginPath();
      c.moveTo(x + 1, ymid - LS * 1.5);
      c.lineTo(x + 5, ymid - LS * 0.7);
      c.lineTo(x + 1.5, ymid);
      c.lineTo(x + 5, ymid + LS * 0.7);
      c.quadraticCurveTo(x, ymid + LS * 0.4, x + 3, ymid + LS * 1.4);
      c.stroke();
    } else {
      const k = Math.log2(sh.type) - 2; // 8 分 = 1, 16 分 = 2 …
      c.beginPath();
      c.moveTo(x + 6, ymid - LS + 1);
      c.lineTo(x + 2, ymid + LS * (k > 1 ? 1.5 : 1));
      c.stroke();
      for (let i = 0; i < k; i++) {
        c.beginPath();
        c.arc(x + 2 - i * 1, ymid - LS + 2 + i * LS * 0.9, 1.8, 0, Math.PI * 2);
        c.fill();
      }
    }
    if (sh.dots) dot(c, x + 10, ymid - LS / 2, COL.rest);
    if (sh.tri) tri(c, x, yOfPos(r, 10), COL.rest);
    c.lineWidth = 1;
  }

  function noteHead(c, x, y, kind) {
    c.beginPath();
    c.ellipse(x, y, kind === 'whole' ? 5.2 : 4.4, 3.3, kind === 'whole' ? 0 : -0.35, 0, Math.PI * 2);
    if (kind === 'filled') c.fill();
    else { c.lineWidth = kind === 'whole' ? 1.8 : 1.4; c.stroke(); c.lineWidth = 1; }
  }

  function drumHead(c, x, y, kind, color, hollow) {
    c.fillStyle = color;
    c.strokeStyle = color;
    c.lineWidth = 1.5;
    if (kind === 'n') noteHead(c, x, y, hollow ? 'hollow' : 'filled');
    else if (kind === 'd') {
      c.beginPath();
      c.moveTo(x, y - 4); c.lineTo(x + 4, y); c.lineTo(x, y + 4); c.lineTo(x - 4, y); c.closePath();
      if (hollow) c.stroke(); else c.fill();
    } else if (kind === 't') {
      c.beginPath();
      c.moveTo(x, y - 4); c.lineTo(x + 4.2, y + 3.4); c.lineTo(x - 4.2, y + 3.4); c.closePath();
      if (hollow) c.stroke(); else c.fill();
    } else {
      c.beginPath();
      c.moveTo(x - 3.5, y - 3.5); c.lineTo(x + 3.5, y + 3.5);
      c.moveTo(x + 3.5, y - 3.5); c.lineTo(x - 3.5, y + 3.5);
      c.stroke();
      if (kind === 'xo') { c.beginPath(); c.arc(x, y - 9, 2.6, 0, Math.PI * 2); c.lineWidth = 1; c.stroke(); }
    }
    c.lineWidth = 1;
  }

  // 加線 (五線の外の音のための短い線)
  function ledger(c, x, r, minPos, maxPos, color, right, left) {
    c.fillStyle = color;
    const x0 = x - 7 - (left ? 8.6 : 0), w = 14 + (left ? 8.6 : 0) + (right ? 8.6 : 0);
    for (let q = -2; q >= minPos; q -= 2) c.fillRect(x0, yOfPos(r, q), w, 1);
    for (let q = 10; q <= maxPos; q += 2) c.fillRect(x0, yOfPos(r, q), w, 1);
  }

  function flags(c, x, y, type, dir, color) {
    const n = type >= 8 ? Math.log2(type) - 2 : 0;
    c.strokeStyle = color;
    c.lineWidth = 1.6;
    for (let i = 0; i < n; i++) {
      const yy = y + dir * i * 5;
      c.beginPath();
      c.moveTo(x, yy);
      c.bezierCurveTo(x + 1, yy + dir * 5, x + 8, yy + dir * 6, x + 6, yy + dir * 13);
      c.stroke();
    }
    c.lineWidth = 1;
  }
  // ナチュラル (文字だと小さく細いので線で描く)。xr は右端、y は音の高さ
  function natural(c, xr, y, color) {
    const w = 6.4, xl = xr - w, s = 0.48 * LS, d = 1.2, t = 2.5, L = 1.8 * LS;
    c.fillStyle = color;
    c.fillRect(xl - 0.6, y - L, 1.5, L + s + d + t / 2); // 左の縦線 (上へ長い)
    c.fillRect(xr - 0.9, y - s - d - t / 2, 1.5, L + s + d + t / 2); // 右の縦線 (下へ長い)
    for (const yy of [y - s, y + s]) { // 右上がりの太い横線 2 本
      c.beginPath();
      c.moveTo(xl, yy + d - t / 2);
      c.lineTo(xr, yy - d - t / 2);
      c.lineTo(xr, yy - d + t / 2);
      c.lineTo(xl, yy + d + t / 2);
      c.closePath();
      c.fill();
    }
  }

  function dot(c, x, y, color) { c.fillStyle = color; c.beginPath(); c.arc(x, y, 1.6, 0, Math.PI * 2); c.fill(); }
  function tri(c, x, y, color) {
    c.fillStyle = color;
    c.font = 'italic 9px serif';
    c.textAlign = 'center';
    c.textBaseline = 'middle';
    c.fillText('3', x, y);
    c.textAlign = 'left';
  }
  function tie(c, x1, x2, y, pos, color, stemUp) {
    if (x2 - x1 < 4) return;
    const up = !stemUp; // 符尾と反対側
    const yy = y + (up ? -5 : 5);
    const h = Math.min(7, (x2 - x1) / 5 + 2);
    c.strokeStyle = color;
    c.lineWidth = 1.2;
    c.beginPath();
    c.moveTo(x1 + 3, yy);
    c.quadraticCurveTo((x1 + x2) / 2, yy + (up ? -h : h), x2 - 3, yy);
    c.stroke();
    c.lineWidth = 1;
  }

  // ================================================================== マウス・タッチ
  let drag = null;

  function locate(ev) {
    const rc = canvas.getBoundingClientRect();
    const x = ev.clientX - rc.left, y = ev.clientY - rc.top;
    const row = Math.floor((y - HEADER + scroller.scrollTop) / STAFF_H);
    const rawTick = (x - GUTTER + scroller.scrollLeft - HEAD_OFF) / ppt;
    return { x, y, row: row >= 0 && row < score.parts.length ? row : -1, rawTick };
  }
  function snapTick(raw) {
    const len = curLen();
    const g = triplet ? len : Math.min(len, TPQ / 4);
    return Math.max(0, Math.round(raw / g) * g);
  }
  function posAt(row, y) { return Math.round((staffBottom(row) - y) / (LS / 2)); }
  function nearestDrum(pos, alt) {
    let best = 0, bd = 99;
    DRUMS.split('').forEach((k, i) => {
      const d = Math.abs(DRUM_POS[k] - pos);
      if (d < bd || (d === bd && alt)) { best = i; bd = d; }
    });
    return best;
  }
  function valueAt(p, row, y, alt) {
    const pos = posAt(row, y);
    if (p.rhythm) return nearestDrum(pos, alt);
    return clamp(keyedOf(pos + clefRef(clefOf(p))), NOTE_MIN, NOTE_MAX);
  }
  function noteAt(row, x, y) {
    const p = score.parts[row];
    if (!p) return null;
    let best = null, bd = 1e9;
    for (const n of p.notes) {
      const hx = xOf(n.tick) + HEAD_OFF;
      if (hx > viewW + 20) break;
      const xe = xOf(n.tick + n.len);
      if (xe < x - 10) continue;
      const hy = yOfPos(row, posOfNote(p, n));
      const dy = Math.abs(y - hy);
      if (dy > 5) continue;
      const dx = x < hx ? hx - x : x <= Math.max(hx + 6, xe) ? 0 : x - xe;
      if (dx > 9) continue;
      const d = dx + dy * 2;
      if (d < bd) { bd = d; best = n; }
    }
    return best;
  }
  // 和音にするか (和音モード、または Alt を押しながら)
  const joinWanted = (p, ev) => !p.rhythm && (chordMode || (ev && ev.altKey));

  function onPointerDown(ev) {
    if (ev.pointerType === 'touch') { onTouchDown(ev); return; }
    if (ev.button === 1) return;
    scroller.focus({ preventScroll: true });
    const L = locate(ev);
    if (L.x < GUTTER) { // パート名の帯: パート選択だけ
      if (L.row >= 0) selectPart(L.row);
      return;
    }
    if (L.y < HEADER) { // 小節番号の帯: カーソル移動
      cursor = snapTick(L.rawTick);
      sel = new Set();
      render();
      updateStatus();
      return;
    }
    if (L.row < 0) return;
    if (L.row !== cur) selectPart(L.row, true);
    const p = score.parts[cur];
    const hit = noteAt(cur, L.x, L.y);
    if (ev.button === 2) { // 右クリック: 削除
      if (hit) { pushUndo(); p.notes = p.notes.filter((n) => n !== hit); sel.delete(hit); changed(); }
      return;
    }
    ev.preventDefault();
    canvas.setPointerCapture(ev.pointerId);
    if (hit) {
      if (ev.shiftKey) { if (sel.has(hit)) sel.delete(hit); else sel.add(hit); render(); updateStatus(); return; }
      if (!sel.has(hit)) sel = new Set([hit]);
      cursor = hit.tick;
      preview(p, hit);
      startDrag(L, false);
    } else if (mode === 'input') {
      const tick = snapTick(L.rawTick);
      const n = insertNote(tick, valueAt(p, cur, L.y, ev.shiftKey), { join: joinWanted(p, ev) });
      startDrag(L, true, n);
      changed();
    } else {
      if (!ev.shiftKey) sel = new Set();
      cursor = snapTick(L.rawTick);
      rubber = { x0: L.x, y0: L.y, x1: L.x, y1: L.y, add: ev.shiftKey };
      render();
    }
    updateStatus();
  }

  function startDrag(L, fresh, n) {
    const p = score.parts[cur];
    drag = {
      x0: L.x, y0: L.y, raw0: L.rawTick, moved: fresh, fresh, undoPushed: fresh,
      orig: [...sel].map((m) => ({ n: m, tick: m.tick, note: m.note, drum: m.drum, pos: posOfNote(p, m) })),
      lastPreview: n ? (p.rhythm ? n.drum : n.note) : null,
    };
  }

  function dragMove(L) {
    const p = score.parts[cur];
    const dxPix = L.x - drag.x0, dyPix = L.y - drag.y0;
    if (!drag.moved && Math.abs(dxPix) < 4 && Math.abs(dyPix) < 3) return;
    if (!drag.undoPushed) { pushUndo(); drag.undoPushed = true; }
    drag.moved = true;
    const g = triplet ? curLen() : Math.min(curLen(), TPQ / 4);
    const dt = drag.fresh ? 0 : Math.round((L.rawTick - drag.raw0) / g) * g;
    const dpos = Math.round(-dyPix / (LS / 2));
    const minTick = Math.min(...drag.orig.map((o) => o.tick));
    const dtc = Math.max(dt, -minTick);
    for (const o of drag.orig) {
      o.n.tick = o.tick + dtc;
      if (p.rhythm) o.n.drum = dpos ? nearestDrum(o.pos + dpos) : o.drum;
      else if (dpos) o.n.note = clamp(keyedOf(spell(o.note, curKey()).d + dpos), NOTE_MIN, NOTE_MAX);
      else o.n.note = o.note;
    }
    sortNotes(p);
    const first = drag.orig[0];
    if (first) {
      const v = p.rhythm ? first.n.drum : first.n.note;
      if (v !== drag.lastPreview) { drag.lastPreview = v; preview(p, first.n); }
    }
    render();
    updateStatus();
  }

  function onPointerMove(ev) {
    if (ev.pointerType === 'touch') { onTouchMove(ev); return; }
    const L = locate(ev);
    if (rubber) {
      rubber.x1 = L.x; rubber.y1 = L.y;
      render();
      return;
    }
    if (drag) { dragMove(L); return; }
    // 入力位置の予告
    if (mode === 'input' && L.row >= 0 && L.x > GUTTER && L.y > HEADER) {
      const p = score.parts[L.row];
      const onNote = noteAt(L.row, L.x, L.y);
      const h = onNote ? null : { row: L.row, tick: snapTick(L.rawTick), value: valueAt(p, L.row, L.y, ev.shiftKey), join: joinWanted(p, ev) };
      if (JSON.stringify(h) !== JSON.stringify(hover)) { hover = h; render(); }
      canvas.style.cursor = onNote ? 'grab' : 'crosshair';
    } else {
      if (hover) { hover = null; render(); }
      canvas.style.cursor = L.row >= 0 && noteAt(L.row, L.x, L.y) ? 'grab' : 'default';
    }
  }

  function finishDrag() {
    const d = drag;
    drag = null;
    if (d.moved) {
      resolveOverlaps(score.parts[cur], [...sel], true);
      changed();
    } else render();
  }

  function onPointerUp(ev) {
    if (ev && ev.pointerType === 'touch') { onTouchUp(ev); return; }
    if (rubber) {
      const p = score.parts[cur];
      const x0 = Math.min(rubber.x0, rubber.x1), x1 = Math.max(rubber.x0, rubber.x1);
      const y0 = Math.min(rubber.y0, rubber.y1), y1 = Math.max(rubber.y0, rubber.y1);
      if (x1 - x0 > 3 || y1 - y0 > 3) {
        for (const n of p.notes) {
          const x = xOf(n.tick) + HEAD_OFF, y = yOfPos(cur, posOfNote(p, n));
          if (x >= x0 - 4 && x <= x1 + 4 && y >= y0 - 4 && y <= y1 + 4) sel.add(n);
        }
      }
      rubber = null;
      render();
      updateStatus();
      return;
    }
    if (drag) finishDrag();
  }

  // ---- タッチ: 1 本指でスクロール、タップで入力・選択、選択中の音符をなぞって移動、2 本指で拡大縮小
  const touches = new Map();
  let touch = null;
  function onTouchDown(ev) {
    ev.preventDefault();
    canvas.setPointerCapture(ev.pointerId);
    touches.set(ev.pointerId, { x: ev.clientX, y: ev.clientY });
    if (touches.size === 2) {
      if (drag) finishDrag();
      const [a, b] = [...touches.values()];
      touch = { mode: 'pinch', d0: Math.hypot(a.x - b.x, a.y - b.y) || 1, z0: +$('#scZoom').value };
      return;
    }
    if (touches.size > 2) return;
    const L = locate(ev);
    touch = { mode: 'pending', id: ev.pointerId, x0: ev.clientX, y0: ev.clientY, sl: scroller.scrollLeft, st: scroller.scrollTop, L };
    if (L.row === cur && L.x > GUTTER && L.y > HEADER) {
      const hit = noteAt(cur, L.x, L.y);
      if (hit && sel.has(hit)) { touch.mode = 'drag'; startDrag(L, false); }
    }
  }
  function onTouchMove(ev) {
    if (!touches.has(ev.pointerId)) return;
    touches.set(ev.pointerId, { x: ev.clientX, y: ev.clientY });
    if (!touch) return;
    if (touch.mode === 'pinch' && touches.size >= 2) {
      const [a, b] = [...touches.values()];
      const z = $('#scZoom');
      z.value = clamp(touch.z0 * (Math.hypot(a.x - b.x, a.y - b.y) / touch.d0), +z.min, +z.max);
      z.dispatchEvent(new Event('input'));
      return;
    }
    if (ev.pointerId !== touch.id) return;
    const dx = ev.clientX - touch.x0, dy = ev.clientY - touch.y0;
    if (touch.mode === 'drag') { dragMove(locate(ev)); return; }
    if (touch.mode === 'pending' && Math.hypot(dx, dy) > 8) touch.mode = 'pan';
    if (touch.mode === 'pan') {
      scroller.scrollLeft = touch.sl - dx;
      scroller.scrollTop = touch.st - dy;
    }
  }
  function onTouchUp(ev) {
    touches.delete(ev.pointerId);
    if (!touch) return;
    if (touch.mode === 'pinch') { if (!touches.size) touch = null; return; }
    if (ev.pointerId !== touch.id) return;
    if (touch.mode === 'drag') finishDrag();
    else if (touch.mode === 'pending' && ev.type === 'pointerup') tapAt(touch.L);
    touch = null;
  }
  function tapAt(L) {
    if (L.x < GUTTER) { if (L.row >= 0) selectPart(L.row); return; }
    if (L.y < HEADER) { cursor = snapTick(L.rawTick); sel = new Set(); render(); updateStatus(); return; }
    if (L.row < 0) return;
    if (L.row !== cur) selectPart(L.row, true);
    const p = score.parts[cur];
    const hit = noteAt(cur, L.x, L.y);
    if (hit) {
      if (mode === 'select') { if (sel.has(hit)) sel.delete(hit); else sel.add(hit); }
      else sel = new Set([hit]);
      cursor = hit.tick;
      preview(p, hit);
    } else if (mode === 'input') {
      insertNote(snapTick(L.rawTick), valueAt(p, cur, L.y, false), { join: joinWanted(p) });
      changed();
    } else {
      sel = new Set();
      cursor = snapTick(L.rawTick);
    }
    render();
    updateStatus();
  }

  // ================================================================== キーボード
  const LETTER_KEYS = { KeyC: 0, KeyD: 1, KeyE: 2, KeyF: 3, KeyG: 4, KeyA: 5, KeyB: 6 };
  const LEN_KEYS = { Digit1: 192, Digit2: 96, Digit3: 48, Digit4: 24, Digit5: 12, Digit6: 6, Numpad1: 192, Numpad2: 96, Numpad3: 48, Numpad4: 24, Numpad5: 12, Numpad6: 6 };

  function lastPitchBefore(p, tick) {
    let last = null;
    let lastTick = -1;
    for (const n of p.notes) {
      if (n.tick >= tick) break;
      if (n.tick !== lastTick) { last = n.note; lastTick = n.tick; } // 和音は一番下の音
    }
    return last ?? (clefOf(p) === 'bass' ? 48 : 60);
  }

  function onKeyDown(e) {
    if (e.target !== scroller) return;
    const p = score.parts[cur];
    const ctrl = e.ctrlKey || e.metaKey;
    let handled = true;
    if (ctrl && e.code === 'KeyZ') { if (e.shiftKey) redo(); else undo(); }
    else if (ctrl && e.code === 'KeyY') redo();
    else if (ctrl && e.code === 'KeyC') copySel(false);
    else if (ctrl && e.code === 'KeyX') copySel(true);
    else if (ctrl && e.code === 'KeyV') paste();
    else if (ctrl && e.code === 'KeyA') { sel = new Set(p.notes); render(); updateStatus(); }
    else if (ctrl && (e.code === 'ArrowLeft' || e.code === 'ArrowRight')) shiftSel((e.code === 'ArrowLeft' ? -1 : 1) * curLen());
    else if (ctrl) handled = false;
    else if (e.code === 'Space') togglePlay();
    else if (e.code === 'Escape') { if (App.isPlaying()) App.stop(); sel = new Set(); render(); updateStatus(); }
    else if (e.code === 'KeyN' && !p.rhythm) setMode(mode === 'input' ? 'select' : 'input'); // リズムパートの N はタンバリン
    else if (e.code in LEN_KEYS) setBaseLen(LEN_KEYS[e.code]);
    else if (e.code === 'Period' || e.code === 'NumpadDecimal') { dotted = !dotted; afterLenChange(); }
    else if (e.code === 'Slash' || e.code === 'NumpadDivide') { triplet = !triplet; afterLenChange(); }
    else if (e.code === 'Delete') deleteSelection();
    else if (e.code === 'Backspace') {
      if (!deleteSelection()) {
        const prev = [...p.notes].reverse().find((n) => n.tick < cursor);
        if (prev) { pushUndo(); p.notes = p.notes.filter((n) => n !== prev); cursor = prev.tick; changed(); }
      }
    } else if (e.code === 'ArrowUp' || e.code === 'ArrowDown') transposeSel((e.code === 'ArrowUp' ? 1 : -1) * (e.shiftKey ? 12 : 1));
    else if (e.code === 'ArrowLeft' || e.code === 'ArrowRight') moveCursor(e.code === 'ArrowLeft' ? -1 : 1);
    else if (e.code === 'Home') { cursor = 0; scrollToTick(0); render(); updateStatus(); }
    else if (e.code === 'End') { cursor = songEnd(); scrollToTick(cursor); render(); updateStatus(); }
    else if (e.code === 'KeyR') restInput();
    else if (p.rhythm && /^Key[A-Z]$/.test(e.code) && DRUMS.includes(e.code[3])) {
      const k = DRUMS.indexOf(e.code[3]);
      // 同じ位置に続けて打つと重ねる (カーソルを戻して同時打ち)
      const tick = e.shiftKey ? Math.max(0, cursor - curLen()) : cursor;
      insertNote(tick, k);
      if (e.shiftKey) cursor = tick + curLen();
      changed();
      scrollToTick(cursor);
    } else if (!p.rhythm && e.code === 'KeyH') toggleChord();
    else if (!p.rhythm && e.code in LETTER_KEYS) {
      const L = LETTER_KEYS[e.code];
      const semi = NATURAL_PC[L] + keyAccs(curKey())[L] + (e.shiftKey ? 1 : 0); // 調号どおり。Shift で半音上げる
      // 和音入力: 直前の和音の一番上の音より上に重ねる
      const prevTick = p.notes.reduce((m, n) => (n.tick < cursor && n.tick > m ? n.tick : m), -1);
      if ((chordMode || e.altKey) && prevTick >= 0) {
        const top = Math.max(...p.notes.filter((n) => n.tick === prevTick).map((n) => n.note));
        let m = null;
        for (let o = 0; o <= 9 && m == null; o++) { const v = (o + 1) * 12 + semi; if (v > top) m = v; }
        if (m != null && m <= NOTE_MAX) {
          insertNote(prevTick, m, { join: true, keepCursor: true });
          changed();
        }
      } else {
        const ref = lastPitchBefore(p, cursor);
        let best = null;
        for (let o = -1; o <= 9; o++) {
          const m = (o + 1) * 12 + semi;
          if (m < NOTE_MIN || m > NOTE_MAX) continue;
          if (best == null || Math.abs(m - ref) < Math.abs(best - ref)) best = m;
        }
        insertNote(cursor, best);
        changed();
        scrollToTick(cursor);
      }
    } else handled = false;
    if (handled) { e.preventDefault(); }
    e.stopPropagation(); // 鍵盤の PC キー演奏に渡さない
    updateStatus();
  }

  function moveCursor(dir) {
    const p = score.parts[cur];
    let target = null;
    if (dir < 0) { for (const n of p.notes) if (n.tick < cursor) target = n; }
    else target = p.notes.find((n) => n.tick > cursor || (n.tick === cursor && !sel.has(n)));
    if (target) {
      cursor = target.tick;
      sel = new Set(p.notes.filter((n) => n.tick === target.tick));
      preview(p, target);
    } else {
      cursor = Math.max(0, cursor + dir * curLen());
      sel = new Set();
    }
    scrollToTick(cursor);
    render();
  }

  function restInput() {
    const p = score.parts[cur];
    pushUndo();
    const len = curLen();
    clearRange(p, cursor, cursor + len);
    cursor += len;
    if (cursor > score.endTick) score.endTick = Math.ceil(cursor / barTicks()) * barTicks();
    sel = new Set();
    changed();
    scrollToTick(cursor);
  }

  function scrollToTick(tick) {
    const x = GUTTER + tick * ppt;
    const l = scroller.scrollLeft;
    if (x < l + GUTTER + 20) scroller.scrollLeft = Math.max(0, x - GUTTER - 60);
    else if (x > l + viewW - 60) scroller.scrollLeft = x - GUTTER - 60;
  }

  // ================================================================== 再生
  function togglePlay() {
    if (App.isPlaying()) { App.stop(); return; }
    playFrom(cursor);
  }
  function playFrom(tick) {
    if (exportTimer) flushExport();
    App.play(tickToSec(tick));
  }

  function tickLoop() {
    const t = App.songTime();
    const nt = t == null ? null : secToTick(t);
    if (nt !== playTick) {
      playTick = nt;
      if (nt != null && $('#scFollow').checked && !drag && !rubber) {
        const x = GUTTER + nt * ppt;
        if (x < scroller.scrollLeft + GUTTER || x > scroller.scrollLeft + viewW - 40) scroller.scrollLeft = x - GUTTER - 30;
      }
      render();
    }
    requestAnimationFrame(tickLoop);
  }

  // ================================================================== パネル (パート一覧・設定・ツールバー)
  function selectPart(i, keepScroll) {
    if (i === cur) return;
    cur = clamp(i, 0, score.parts.length - 1);
    sel = new Set();
    refreshParts();
    refreshInspector();
    render();
    updateStatus();
    if (!keepScroll) {
      const y = HEADER + cur * STAFF_H;
      if (y < scroller.scrollTop + HEADER || y + STAFF_H > scroller.scrollTop + viewH) scroller.scrollTop = Math.max(0, y - HEADER - 10);
    }
  }

  function partLabel(p) {
    return p.rhythm ? 'ドラム (リズム)' : `@${p.patch} ${App.patchName(p.patch)}`;
  }

  function refreshParts() {
    const box = $('#scParts');
    const rows = box.children;
    while (rows.length > score.parts.length) box.lastChild.remove();
    score.parts.forEach((p, i) => {
      let row = rows[i];
      if (!row) {
        row = document.createElement('div');
        row.className = 'prt';
        row.innerHTML = '<span class="pchip"></span><span class="picon"></span><span class="pinst"></span><span class="pcount"></span>';
        row.addEventListener('click', () => selectPart(+row.dataset.i));
        box.appendChild(row);
      }
      row.dataset.i = i;
      row.classList.toggle('cur', i === cur);
      const chip = row.children[0];
      chip.textContent = p.name;
      chip.style.background = App.trackColor(p.name);
      const ik = p.rhythm ? 'kit' : FMIcons.keyOf(p.patch);
      if (row.dataset.icon !== ik) { row.dataset.icon = ik; row.children[1].innerHTML = FMIcons.svg(ik, 20); }
      row.children[2].textContent = partLabel(p);
      row.children[3].textContent = `${p.notes.length}`;
    });
    $('#scPartCount').textContent = `${melodicCount()}/${MAX_MELODIC}${score.parts.some((p) => p.rhythm) ? ' + R' : ''}`;
    $('#scAddPart').disabled = melodicCount() >= MAX_MELODIC;
    $('#scAddDrum').disabled = score.parts.some((p) => p.rhythm);
  }

  function buildPatchSelect() {
    const s = $('#scPatch');
    s.innerHTML = '';
    App.PATCH_FAMILIES.forEach((fam, f) => {
      const g = document.createElement('optgroup');
      g.label = fam;
      for (let i = f * 8; i < f * 8 + 8; i++) g.appendChild(new Option(`@${i} ${App.patchName(i)}`, i));
      s.appendChild(g);
    });
  }

  function refreshInspector() {
    const p = score.parts[cur];
    if (!p) return;
    const s = $('#scPatch');
    s.disabled = p.rhythm;
    if (!p.rhythm) {
      for (const o of s.options) { const i = +o.value; const t = `@${i} ${App.patchName(i)}`; if (o.text !== t) o.text = t; }
      s.value = p.patch;
    } else s.value = '';
    $('#scVol').value = p.vol; $('#scVolV').textContent = p.vol;
    $('#scPan').value = p.pan; $('#scPanV').textContent = p.pan;
    $('#scPan').disabled = p.rhythm;
    $('#scQ').value = Math.round(p.q); $('#scQV').textContent = fmtNum(p.q);
    $('#scQ').disabled = p.rhythm;
    $('#scClef').value = p.clef;
    $('#scClef').disabled = p.rhythm;
    $('#scPartUp').disabled = cur === 0;
    $('#scPartDown').disabled = cur >= score.parts.length - 1;
    $('#scPartDel').disabled = score.parts.length <= 1;
  }

  function refreshToolbar() {
    for (const b of document.querySelectorAll('#scLens button')) b.classList.toggle('on', +b.dataset.len === baseLen);
    for (const b of document.querySelectorAll('#scMode button')) b.classList.toggle('on', b.dataset.mode === mode);
    $('#scDot').classList.toggle('on', dotted);
    $('#scChord').classList.toggle('on', chordMode);
    $('#scChord').disabled = !!(score.parts[cur] && score.parts[cur].rhythm);
    $('#scDel').disabled = !sel.size;
    $('#scSemiUp').disabled = $('#scSemiDown').disabled = !sel.size || !!(score.parts[cur] && score.parts[cur].rhythm);
    $('#scKey').value = curKey();
    $('#scTri').classList.toggle('on', triplet);
    $('#scUndo').disabled = !undoStack.length;
    $('#scRedo').disabled = !redoStack.length;
    const m = `${score.meter[0]}/${score.meter[1]}`;
    const ms = $('#scMeter');
    if (![...ms.options].some((o) => o.value === m)) ms.appendChild(new Option(m));
    ms.value = m;
    if (document.activeElement !== $('#scTempo')) $('#scTempo').value = fmtNum(score.tempos[0] ? score.tempos[0].bpm : 120);
    if (document.activeElement !== $('#scBars')) $('#scBars').value = Math.ceil(songEnd() / barTicks());
    canvas.style.cursor = mode === 'input' ? 'crosshair' : 'default';
  }

  function setMode(m) { mode = m; hover = null; refreshToolbar(); render(); }
  function toggleChord() { chordMode = !chordMode; hover = null; refreshToolbar(); render(); }
  function setBaseLen(l) { baseLen = l; afterLenChange(); }
  function afterLenChange() {
    if (baseLen === 192 && dotted) dotted = false;
    refreshToolbar();
    if (sel.size) setLenOfSel();
    else render();
  }

  const LEN_JA = new Map([[192, '全'], [144, '付点2分'], [96, '2分'], [72, '付点4分'], [64, '2分3連'], [48, '4分'], [36, '付点8分'], [32, '4分3連'],
    [24, '8分'], [18, '付点16分'], [16, '8分3連'], [12, '16分'], [9, '付点32分'], [8, '16分3連'], [6, '32分'], [4, '32分3連'], [3, '64分']]);
  const lenJa = (t) => LEN_JA.get(t) || `${t}tick`;
  function posText(tick) {
    const bar = barTicks();
    const beat = WHOLE / score.meter[1];
    const b = Math.floor(tick / bar);
    const inBar = tick - b * bar;
    const bt = Math.floor(inBar / beat);
    const rest = inBar - bt * beat;
    return `${b + 1}小節 ${bt + 1}拍${rest ? `+${rest}` : ''}`;
  }
  function updateStatus() {
    const p = score.parts[cur];
    let s = `カーソル ${posText(cursor)} ・ 長さ ${lenJa(curLen())}`;
    if (chordMode && !p.rhythm) s += ' ・ 和音入力';
    if (sel.size === 1) {
      const n = [...sel][0];
      s += ` ・ 選択: ${p.rhythm ? App.DRUM_JA[n.drum] : noteLabel(n.note)} ${lenJa(n.len)}`;
    } else if (sel.size > 1) {
      const list = [...sel];
      const chord = !p.rhythm && list.every((n) => n.tick === list[0].tick);
      s += chord ? ` ・ 和音: ${list.sort((a, b) => a.note - b.note).map((n) => noteLabel(n.note)).join(' ')}` : ` ・ ${sel.size} 個選択`;
    }
    $('#scStatus').textContent = s;
    refreshToolbar();
  }

  // 調号に合わせた音名 (例: B♭4)
  function noteLabel(midi) {
    const sp = spell(midi, curKey());
    return 'CDEFGAB'[((sp.d % 7) + 7) % 7] + (sp.acc > 0 ? '♯' : sp.acc < 0 ? '♭' : '') + Math.floor(sp.d / 7);
  }

  function nextPartName() {
    const used = new Set(score.parts.map((p) => p.name));
    for (let k = 0; k < 10; k++) {
      for (let c = 0; c < 26; c++) {
        const L = String.fromCharCode(65 + c);
        if (L === 'R') continue;
        const n = k ? `${L}${k + 1}` : L;
        if (!used.has(n)) return n;
      }
    }
    return null;
  }

  function setupPanel() {
    buildPatchSelect();
    for (const b of document.querySelectorAll('#scLens button')) b.addEventListener('click', () => { setBaseLen(+b.dataset.len); scroller.focus({ preventScroll: true }); });
    for (const b of document.querySelectorAll('#scMode button')) b.addEventListener('click', () => { setMode(b.dataset.mode); scroller.focus({ preventScroll: true }); });
    $('#scDot').addEventListener('click', () => { dotted = !dotted; afterLenChange(); scroller.focus({ preventScroll: true }); });
    $('#scTri').addEventListener('click', () => { triplet = !triplet; afterLenChange(); scroller.focus({ preventScroll: true }); });
    $('#scRest').addEventListener('click', () => { restInput(); scroller.focus({ preventScroll: true }); });
    $('#scChord').addEventListener('click', () => { toggleChord(); scroller.focus({ preventScroll: true }); });
    $('#scDel').addEventListener('click', () => { deleteSelection(); scroller.focus({ preventScroll: true }); });
    $('#scSemiUp').addEventListener('click', () => { transposeSel(1); scroller.focus({ preventScroll: true }); });
    $('#scSemiDown').addEventListener('click', () => { transposeSel(-1); scroller.focus({ preventScroll: true }); });
    const ks = $('#scKey');
    for (let k = 7; k >= -7; k--) ks.appendChild(new Option(`${k > 0 ? '♯' + k : k < 0 ? '♭' + -k : '♮'}  ${KEY_NAMES[k]}`, k));
    ks.addEventListener('change', () => {
      pushUndo();
      score.key = +ks.value;
      changed();
    });
    $('#scUndo').addEventListener('click', undo);
    $('#scRedo').addEventListener('click', redo);
    $('#scPlay').addEventListener('click', () => playFrom(cursor));
    $('#scPlayTop').addEventListener('click', () => playFrom(0));
    $('#scStop').addEventListener('click', () => App.stop());
    $('#scMeter').addEventListener('change', (e) => {
      const [n, d] = e.target.value.split('/').map(Number);
      pushUndo();
      const bars = Math.ceil(score.endTick / barTicks());
      score.meter = [n, d];
      score.endTick = Math.max(barTicks() * bars, 1);
      changed();
    });
    $('#scTempo').addEventListener('change', (e) => {
      const v = clamp(+e.target.value || 120, 20, 400);
      pushUndo();
      if (!score.tempos.length || score.tempos[0].tick > 0) score.tempos.unshift({ tick: 0, bpm: v });
      else score.tempos[0].bpm = v;
      changed();
    });
    $('#scTempoAt').addEventListener('click', () => {
      const ex = score.tempos.find((t) => t.tick === cursor);
      const cur0 = ex ? ex.bpm : tempoSegs().filter((g) => g.tick <= cursor).pop().bpm;
      const ans = prompt(`${posText(cursor)} からのテンポ (BPM)。空欄でこの位置のテンポ変更を削除します。`, fmtNum(cur0));
      if (ans == null) return;
      pushUndo();
      score.tempos = score.tempos.filter((t) => t.tick !== cursor || cursor === 0);
      const v = parseFloat(ans);
      if (ans.trim() !== '' && v > 0) {
        const t = score.tempos.find((x) => x.tick === cursor);
        if (t) t.bpm = clamp(v, 20, 400); else score.tempos.push({ tick: cursor, bpm: clamp(v, 20, 400) });
      }
      score.tempos.sort((a, b) => a.tick - b.tick);
      changed();
    });
    $('#scBars').addEventListener('change', (e) => {
      const n = clamp(Math.round(+e.target.value) || 1, 1, 999);
      pushUndo();
      score.endTick = n * barTicks();
      changed();
    });
    $('#scZoom').addEventListener('input', (e) => {
      const center = (scroller.scrollLeft + viewW / 2 - GUTTER) / ppt;
      ppt = +e.target.value;
      updateSize();
      scroller.scrollLeft = Math.max(0, center * ppt + GUTTER - viewW / 2);
      render();
    });

    $('#scAddPart').addEventListener('click', () => {
      if (melodicCount() >= MAX_MELODIC) return;
      const name = nextPartName();
      if (!name) return;
      pushUndo();
      const p = newPart(name, false, 0);
      const ri = score.parts.findIndex((x) => x.rhythm);
      const at = ri >= 0 ? ri : score.parts.length;
      score.parts.splice(at, 0, p);
      cur = at;
      sel = new Set();
      changed();
      selectPart(at);
    });
    $('#scAddDrum').addEventListener('click', () => {
      if (score.parts.some((p) => p.rhythm)) return;
      pushUndo();
      score.parts.push(newPart('R', true));
      cur = score.parts.length - 1;
      sel = new Set();
      changed();
    });
    $('#scPartDel').addEventListener('click', () => {
      if (score.parts.length <= 1) return;
      const p = score.parts[cur];
      if (p.notes.length && !confirm(`パート ${p.name} (${p.notes.length} 音) を削除します。よろしいですか?`)) return;
      pushUndo();
      score.parts.splice(cur, 1);
      cur = clamp(cur, 0, score.parts.length - 1);
      sel = new Set();
      changed();
    });
    const movePart = (d) => {
      const j = cur + d;
      if (j < 0 || j >= score.parts.length) return;
      pushUndo();
      [score.parts[cur], score.parts[j]] = [score.parts[j], score.parts[cur]];
      cur = j;
      changed();
    };
    $('#scPartUp').addEventListener('click', () => movePart(-1));
    $('#scPartDown').addEventListener('click', () => movePart(1));

    const partField = (id, key, fmt) => {
      const el = $(id);
      let pushed = false;
      el.addEventListener('input', () => {
        const p = score.parts[cur];
        if (!pushed) { pushUndo(); pushed = true; }
        const v = key === 'clef' ? el.value : +el.value;
        const old = p[key];
        p[key] = v;
        // 既定値と同じになった個別指定は消す
        if (key !== 'clef') for (const n of p.notes) if (n[key] === v) delete n[key];
        if (key === 'patch' && !p.rhythm && old !== v) App.previewNote(v, lastPitchBefore(p, cursor), 400, p.pan);
        if (fmt) $(fmt).textContent = key === 'q' ? fmtNum(v) : v;
        changed();
      });
      el.addEventListener('change', () => { pushed = false; });
    };
    partField('#scPatch', 'patch');
    partField('#scVol', 'vol', '#scVolV');
    partField('#scPan', 'pan', '#scPanV');
    partField('#scQ', 'q', '#scQV');
    partField('#scClef', 'clef');
  }

  // ================================================================== MML 欄との同期
  function loadFromMML(text, keepView) {
    const { score: s } = importMML(text);
    score = s;
    cur = keepView ? clamp(cur, 0, score.parts.length - 1) : 0;
    sel = new Set();
    if (!keepView) {
      cursor = 0;
      undoStack.length = 0;
      redoStack.length = 0;
      scroller.scrollLeft = 0;
      scroller.scrollTop = 0;
    }
    lastExported = text;
    changed({ noExport: true });
    updateStatus();
  }

  function init() {
    canvas = $('#scCanvas');
    ctx = canvas.getContext('2d');
    scroller = $('#scScroll');
    inner = $('#scInner');
    setupPanel();
    setupMap('#scHMap', 'h');
    setupMap('#scVMap', 'v');
    canvas.addEventListener('pointerdown', onPointerDown);
    canvas.addEventListener('pointermove', onPointerMove);
    canvas.addEventListener('pointerup', onPointerUp);
    canvas.addEventListener('pointercancel', onPointerUp);
    canvas.addEventListener('pointerleave', () => { if (hover && !drag) { hover = null; render(); } });
    canvas.addEventListener('contextmenu', (e) => e.preventDefault());
    scroller.addEventListener('scroll', render);
    scroller.addEventListener('keydown', onKeyDown);
    scroller.addEventListener('wheel', (e) => {
      if (!e.ctrlKey) return;
      e.preventDefault();
      const z = $('#scZoom');
      z.value = clamp(+z.value * (e.deltaY < 0 ? 1.1 : 1 / 1.1), +z.min, +z.max);
      z.dispatchEvent(new Event('input'));
    }, { passive: false });
    new ResizeObserver(fitCanvas).observe(scroller);

    loadFromMML(App.getMML(), false);
    window.addEventListener('fme:songloaded', () => loadFromMML(App.getMML(), false));
    // MML 欄を手で書き換えたら楽譜に反映 (少し待ってから)
    let t = 0;
    $('#mml').addEventListener('input', () => {
      clearTimeout(t);
      t = setTimeout(() => {
        const text = App.getMML();
        if (text === lastExported) return;
        pushUndo();
        loadFromMML(text, true);
      }, 700);
    });
    fitCanvas();
    requestAnimationFrame(tickLoop);
  }

  // テスト用
  window.FMScore = { importMML, exportMML, spell, get score() { return score; } };

  init();
})();
