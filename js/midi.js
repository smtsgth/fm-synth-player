/*
 * midi.js — スタンダード MIDI ファイル (SMF) の読み込み・書き出し
 *
 * MIDIFile.parse(arrayBuffer)            → { format, division, tracks: [[{tick, type, ...}]] }
 * MIDIFile.toScore(arrayBuffer, opts)    → { score, warnings }   楽譜エディタの楽譜モデル (score.js と同じ形) に変換
 * MIDIFile.fromMML(text, opts)           → Uint8Array (SMF フォーマット 1、分解能 48)
 *
 * 読み込み時の変換
 *   - 時刻は 4 分音符 = 48 ティックに直し、32 分音符 (6) か 16 分 3 連符 (8) の近い方に寄せる
 *   - チャンネルごとに音を「同時に始まり同じ長さの音 = 和音」にまとめ、重なる音は別パートに分ける
 *   - チャンネル 10 はリズムパート (GM のドラム番号を B S H … に対応づけ)
 *   - プログラムチェンジ = 音色番号 (@0〜@127 は GM の並び)、ベロシティ・CC7・CC11 = 音量、CC10 = パン
 */
const MIDIFile = (() => {
  'use strict';

  const TPQ = 48;
  const clamp = (v, lo, hi) => Math.min(hi, Math.max(lo, v));

  // ドラム (MML のリズムトラックの文字) ⇄ GM のドラム番号
  const DRUM_TO_GM = { B: 36, S: 38, H: 42, O: 46, C: 49, Y: 51, T: 50, M: 47, L: 45, P: 39, W: 37, K: 56, F: 41, G: 62, U: 64, N: 54, X: 70, Q: 75 };
  const GM_TO_DRUM = {
    35: 'B', 36: 'B', 37: 'W', 38: 'S', 39: 'P', 40: 'S', 41: 'F', 42: 'H', 43: 'F', 44: 'H', 45: 'L', 46: 'O', 47: 'M', 48: 'T',
    49: 'C', 50: 'T', 51: 'Y', 52: 'C', 53: 'Y', 54: 'N', 55: 'C', 56: 'K', 57: 'C', 58: 'Q', 59: 'Y', 60: 'G', 61: 'U',
    62: 'G', 63: 'G', 64: 'U', 65: 'T', 66: 'L', 67: 'K', 68: 'K', 69: 'X', 70: 'X', 71: 'Q', 72: 'Q', 73: 'X', 74: 'X',
    75: 'Q', 76: 'Q', 77: 'Q', 78: 'G', 79: 'U', 80: 'K', 81: 'K', 82: 'X', 27: 'S', 28: 'S', 29: 'P', 30: 'P', 31: 'W',
    32: 'W', 33: 'W', 34: 'K',
  };

  // ================================================================== 読み込み
  function parse(buf) {
    const d = new DataView(buf);
    let p = 0;
    const need = (n) => { if (p + n > d.byteLength) throw new Error('ファイルが途中で終わっています'); };
    const u8 = () => { need(1); return d.getUint8(p++); };
    const u16 = () => { need(2); const v = d.getUint16(p); p += 2; return v; };
    const u32 = () => { need(4); const v = d.getUint32(p); p += 4; return v; };
    const tag = () => { need(4); let s = ''; for (let i = 0; i < 4; i++) s += String.fromCharCode(d.getUint8(p++)); return s; };
    const vlq = () => { let v = 0; for (let i = 0; i < 4; i++) { const b = u8(); v = (v << 7) | (b & 0x7f); if (!(b & 0x80)) return v; } return v; };

    // RIFF でくるまれた RMID にも対応
    if (tag() === 'RIFF') {
      p = 12;
      while (p + 8 <= d.byteLength) {
        const id = tag(), len = d.getUint32(p, true);
        p += 4;
        if (id === 'data') break;
        p += len + (len & 1);
      }
    } else p = 0;
    if (tag() !== 'MThd') throw new Error('MIDI ファイルではありません (MThd がありません)');
    const hlen = u32();
    const hstart = p;
    const format = u16(), ntrks = u16(), division = u16();
    p = hstart + hlen;
    if (division & 0x8000) throw new Error('SMPTE 形式の時間単位には対応していません');
    const tracks = [];
    for (let t = 0; t < ntrks && p + 8 <= d.byteLength; t++) {
      const id = tag();
      const len = u32();
      const end = Math.min(d.byteLength, p + len);
      if (id !== 'MTrk') { p = end; t--; continue; }
      const evs = [];
      let tick = 0, running = 0;
      while (p < end) {
        tick += vlq();
        let st = d.getUint8(p);
        if (st & 0x80) { p++; if (st < 0xf0) running = st; } else st = running;
        if (st === 0xff) {
          const type = u8();
          const l = vlq();
          need(l);
          const data = new Uint8Array(buf, p, l);
          p += l;
          evs.push({ tick, type: 'meta', meta: type, data });
          if (type === 0x2f) break;
        } else if (st === 0xf0 || st === 0xf7) {
          const len = vlq(); // "p += vlq()" と書くと vlq() が進めた分が失われる
          p += len;
        } else {
          const hi = st & 0xf0, ch = st & 0x0f;
          if (!hi) throw new Error('MIDI データが壊れています');
          const a = u8();
          const b = hi === 0xc0 || hi === 0xd0 ? 0 : u8();
          if (hi === 0x90 && b > 0) evs.push({ tick, type: 'on', ch, note: a, vel: b });
          else if (hi === 0x80 || hi === 0x90) evs.push({ tick, type: 'off', ch, note: a });
          else if (hi === 0xb0) evs.push({ tick, type: 'cc', ch, cc: a, value: b });
          else if (hi === 0xc0) evs.push({ tick, type: 'program', ch, program: a });
        }
      }
      p = end;
      tracks.push(evs);
    }
    return { format, division, tracks };
  }

  // 時刻を 4 分音符 = 48 に直して、6 (32 分) か 8 (16 分 3 連) の格子の近い方に寄せる
  function snap(t) {
    const a = Math.round(t / 6) * 6, b = Math.round(t / 8) * 8;
    return Math.abs(b - t) < Math.abs(a - t) - 0.01 ? b : a;
  }

  const NICE_LENS = [192, 96, 48, 24, 12, 6, 144, 72, 36, 18, 9, 64, 32, 16, 8, 288, 384];
  const dbOf = (x) => (x <= 0 ? -96 : 40 * Math.log10(x / 127));
  const volOf = (vel, cc7, cc11) => clamp(Math.round(15 + (dbOf(vel) + dbOf(cc7) + dbOf(cc11)) / 2), 1, 15);

  function partNames(n) {
    const out = [];
    for (let k = 0; out.length < n && k < 10; k++) {
      for (let c = 0; c < 26 && out.length < n; c++) {
        const L = String.fromCharCode(65 + c);
        if (L === 'R') continue;
        out.push(k ? `${L}${k + 1}` : L);
      }
    }
    return out;
  }

  function mostCommon(arr, def) {
    const m = new Map();
    let best = def, bc = 0;
    for (const v of arr) { const c = (m.get(v) || 0) + 1; m.set(v, c); if (c > bc) { bc = c; best = v; } }
    return best;
  }

  function toScore(buf, opts = {}) {
    const maxParts = opts.maxParts || 32;
    const mf = parse(buf);
    const scale = TPQ / (mf.division || 480);
    const warnings = [];
    const tempos = [], meters = [], keys = [];
    const notes = []; // {start, end, ch, note, vel, program, vol, pan, track}
    const chState = Array.from({ length: 16 }, () => ({ program: 0, cc7: 100, cc11: 127, pan: 64 }));
    // 全トラックのイベントを時刻順に処理する (コントロールチェンジが他のトラックにあることもある)
    const all = [];
    mf.tracks.forEach((evs, ti) => evs.forEach((e, k) => all.push({ ...e, track: ti, k })));
    all.sort((a, b) => a.tick - b.tick || a.track - b.track || a.k - b.k);
    const open = new Map(); // ch*128+note → [note obj]
    for (const e of all) {
      const t = e.tick * scale;
      if (e.type === 'meta') {
        if (e.meta === 0x51 && e.data.length >= 3) {
          const us = (e.data[0] << 16) | (e.data[1] << 8) | e.data[2];
          if (us > 0) tempos.push({ tick: snap(t), bpm: clamp(Math.round((60e6 / us) * 100) / 100, 20, 400) });
        } else if (e.meta === 0x58 && e.data.length >= 2) meters.push({ tick: t, n: e.data[0], d: Math.pow(2, e.data[1]) });
        else if (e.meta === 0x59 && e.data.length >= 1) keys.push({ tick: t, sf: (e.data[0] << 24) >> 24 });
        continue;
      }
      const cs = chState[e.ch];
      if (e.type === 'program') cs.program = e.program;
      else if (e.type === 'cc') {
        if (e.cc === 7) cs.cc7 = e.value;
        else if (e.cc === 11) cs.cc11 = e.value;
        else if (e.cc === 10) cs.pan = e.value;
      } else if (e.type === 'on') {
        const n = { start: t, end: null, ch: e.ch, note: e.note, vel: e.vel, program: cs.program, vol: volOf(e.vel, cs.cc7, cs.cc11), pan: cs.pan, track: e.track };
        const key = e.ch * 128 + e.note;
        if (!open.has(key)) open.set(key, []);
        open.get(key).push(n);
        notes.push(n);
      } else if (e.type === 'off') {
        const q = open.get(e.ch * 128 + e.note);
        if (q && q.length) q.shift().end = t;
      }
    }
    let lastTick = 0;
    for (const n of notes) { if (n.end == null) n.end = n.start + TPQ; lastTick = Math.max(lastTick, n.end); }

    // 拍子・調
    let meter = [4, 4];
    const m0 = meters.find((m) => m.tick < TPQ);
    if (m0 && [1, 2, 4, 8, 16].includes(m0.d) && m0.n >= 1 && m0.n <= 32) meter = [m0.n, m0.d];
    if (meters.some((m) => m.tick >= TPQ && (m.n !== meter[0] || m.d !== meter[1]))) warnings.push('途中の拍子の変更は無視しました');
    const k0 = keys.find((k) => k.tick < TPQ);
    const key = k0 ? clamp(k0.sf, -7, 7) : null;

    // グループ (トラック × チャンネル) ごとに処理
    const groups = new Map();
    for (const n of notes) {
      const g = `${n.track}:${n.ch}`;
      if (!groups.has(g)) groups.set(g, []);
      groups.get(g).push(n);
    }
    const parts = [];
    let rhythm = null;
    let dropped = 0, droppedDrums = 0;
    const order = [...groups.entries()].sort((a, b) => a[1][0].start - b[1][0].start);
    // 先に入っているパートの数を数えながら、メロディのパートを作る
    const melodicLanes = [];
    for (const [, list] of order) {
      list.sort((a, b) => a.start - b.start || a.note - b.note);
      const ch = list[0].ch;
      if (ch === 9) {
        if (!rhythm) rhythm = { name: 'R', rhythm: true, patch: 0, vol: 12, pan: 64, q: 7, clef: 'auto', notes: [] };
        for (const n of list) {
          const k = GM_TO_DRUM[n.note];
          if (!k) { droppedDrums++; continue; }
          const s = snap(n.start);
          const e = Math.max(s + 6, snap(n.end));
          rhythm.notes.push({ tick: s, len: Math.min(e - s, TPQ), drum: opts.drums ? opts.drums.indexOf(k) : 'BSHOCYTMLPWKFGUNXQ'.indexOf(k), vol: n.vol });
        }
        continue;
      }
      // 音の長さを決める: 次の音の始まりまでの隙間が小さければ詰める (スタッカート気味の演奏データを読みやすくする)
      const starts = [...new Set(list.map((n) => snap(n.start)))].sort((a, b) => a - b);
      const q = list.map((n) => {
        const s = snap(n.start);
        const raw = Math.max(1, n.end - n.start);
        let e = Math.max(s + 6, snap(n.end));
        const nx = starts.find((x) => x > s);
        if (nx != null && e < nx && nx - e <= Math.max(12, (nx - s) * 0.25)) e = nx;
        else {
          // 演奏データは楽譜の音価より短いことが多いので、単純な音価 (付点なし → 付点 → 3 連) のうち
          // 実際の長さの 6 割〜1 倍に収まり、次の音にかからない最初のものに寄せる
          const c = NICE_LENS.find((L) => raw / L >= 0.6 && raw / L <= 1.05 && (nx == null || s + L <= nx));
          if (c) e = s + c;
        }
        return { tick: s, len: e - s, note: n.note, vol: n.vol, patch: n.program, pan: n.pan };
      });
      // 和音 (同時に始まり同じ長さ) ごとにまとめ、重なる音は別のレーンへ
      const lanes = [];
      for (const n of q) {
        let lane = lanes.find((L) => L.lastTick === n.tick && L.lastLen === n.len && L.chordSize < 8);
        if (!lane) {
          const free = lanes.filter((L) => L.end <= n.tick);
          if (free.length) {
            free.sort((a, b) => Math.abs(a.lastNote - n.note) - Math.abs(b.lastNote - n.note));
            lane = free[0];
          }
        }
        if (!lane) { lane = { notes: [], end: 0, lastTick: -1, lastLen: 0, chordSize: 0, lastNote: n.note }; lanes.push(lane); }
        if (lane.lastTick === n.tick) lane.chordSize++;
        else lane.chordSize = 1;
        lane.notes.push(n);
        lane.lastTick = n.tick;
        lane.lastLen = n.len;
        lane.lastNote = n.note;
        lane.end = n.tick + n.len;
      }
      for (const L of lanes) melodicLanes.push(L.notes);
    }
    // パートが多すぎるときは音の少ないものから落とす
    let keep = melodicLanes.map((ns, i) => ({ ns, i }));
    if (keep.length > maxParts) {
      keep.sort((a, b) => b.ns.length - a.ns.length);
      for (const k of keep.slice(maxParts)) dropped += k.ns.length;
      keep = keep.slice(0, maxParts).sort((a, b) => a.i - b.i);
    }
    const names = partNames(keep.length);
    keep.forEach(({ ns }, i) => {
      const vol = mostCommon(ns.map((n) => n.vol), 12);
      const patch = mostCommon(ns.map((n) => n.patch), 0);
      const pan = mostCommon(ns.map((n) => n.pan), 64);
      // 強弱の細かい揺れは消す (ほとんどの音が既定値の ±1 なら全部そろえる)
      const near = ns.filter((n) => Math.abs(n.vol - vol) <= 1).length / ns.length;
      const part = { name: names[i], rhythm: false, patch, vol, pan, q: 7, clef: 'auto', notes: [] };
      for (const n of ns) {
        const o = { tick: n.tick, len: n.len, note: clamp(n.note, 12, 119) };
        if (near < 0.9 && n.vol !== vol) o.vol = n.vol;
        if (n.patch !== patch) o.patch = n.patch;
        if (n.pan !== pan) o.pan = n.pan;
        part.notes.push(o);
      }
      parts.push(part);
    });
    if (rhythm) {
      const vol = mostCommon(rhythm.notes.map((n) => n.vol), 12);
      rhythm.vol = vol;
      const near = rhythm.notes.filter((n) => Math.abs(n.vol - vol) <= 1).length / Math.max(1, rhythm.notes.length);
      for (const n of rhythm.notes) if (near >= 0.9 || n.vol === vol) delete n.vol;
      parts.push(rhythm);
    }
    if (dropped) warnings.push(`パートが ${maxParts} を超えたため ${dropped} 音を省きました`);
    if (droppedDrums) warnings.push(`対応するドラムのない打楽器 ${droppedDrums} 音を省きました`);
    if (!parts.length) throw new Error('音符がありません');
    const bar = Math.round((TPQ * 4 * meter[0]) / meter[1]);
    // 先頭の音のない小節 (音色設定などのための準備の小節) を詰める
    const firstTick = Math.min(...parts.map((p) => (p.notes.length ? p.notes[0].tick : Infinity)));
    const shift = opts.keepLeadingRest || !Number.isFinite(firstTick) ? 0 : Math.floor(firstTick / bar) * bar;
    if (shift > 0) {
      for (const p of parts) for (const n of p.notes) n.tick -= shift;
      warnings.push(`先頭の音のない ${shift / bar} 小節を詰めました`);
    }
    const endTick = Math.max(bar, Math.ceil((snap(lastTick) - shift) / bar) * bar);
    // テンポ: 詰めた位置で効いているものを先頭に置き、曲の終わりより後ろのものは捨てる
    const tp = tempos.slice().sort((a, b) => a.tick - b.tick);
    let startBpm = 120;
    for (const t of tp) if (t.tick <= shift) startBpm = t.bpm;
    const tmap = new Map([[0, startBpm]]);
    for (const t of tp) if (t.tick > shift && t.tick - shift < endTick) tmap.set(t.tick - shift, t.bpm); // 同じ位置は最後のもの
    const score = {
      meter, key, tempos: [...tmap.entries()].map(([tick, bpm]) => ({ tick, bpm })).sort((a, b) => a.tick - b.tick),
      endTick, parts,
    };
    return { score, warnings };
  }

  // ================================================================== 書き出し
  function fromMML(text, opts = {}) {
    const gmOf = opts.gmOf || ((p) => (p < 128 ? p : 0));
    const res = MML.compile(text);
    const drums = MML.DRUMS;
    const mm = /^\s*#meter\s+(\d+)\s*\/\s*(\d+)/m.exec(text);
    const meter = mm && [1, 2, 4, 8, 16].includes(+mm[2]) ? [clamp(+mm[1], 1, 32), +mm[2]] : [4, 4];
    const km = /^\s*#key\s+([+-]?\d+)/m.exec(text);
    const key = km ? clamp(+km[1], -7, 7) : 0;

    const chunks = [];
    const vlq = (v, out) => {
      v = Math.max(0, Math.round(v));
      const bytes = [v & 0x7f];
      while ((v >>= 7)) bytes.unshift((v & 0x7f) | 0x80);
      out.push(...bytes);
    };
    const track = (events) => {
      // events: {tick, order, bytes}
      events.sort((a, b) => a.tick - b.tick || a.order - b.order);
      const out = [];
      let last = 0;
      for (const e of events) {
        vlq(e.tick - last, out);
        out.push(...e.bytes);
        last = e.tick;
      }
      vlq(0, out);
      out.push(0xff, 0x2f, 0x00);
      return out;
    };
    const meta = (type, data) => {
      const out = [0xff, type];
      vlq(data.length, out);
      out.push(...data);
      return out;
    };
    const textBytes = (s) => [...new TextEncoder().encode(s)];

    // 0 番トラック: テンポ・拍子・調
    const cond = [];
    cond.push({ tick: 0, order: 0, bytes: meta(0x58, [meter[0], Math.round(Math.log2(meter[1])), 24, 8]) });
    cond.push({ tick: 0, order: 0, bytes: meta(0x59, [key & 0xff, 0]) });
    for (const t of res.tempos) {
      const us = Math.round(60e6 / t.bpm);
      cond.push({ tick: Math.round(t.tick), order: 0, bytes: meta(0x51, [(us >> 16) & 0xff, (us >> 8) & 0xff, us & 0xff]) });
    }
    chunks.push(track(cond));

    // チャンネルの割り当て: 15 トラック以下ならトラックごと、それ以上は同じ音色をまとめる
    const melodic = res.tracks.filter((t) => !t.rhythm);
    const chans = [0, 1, 2, 3, 4, 5, 6, 7, 8, 10, 11, 12, 13, 14, 15];
    const chOf = new Map();
    if (melodic.length <= chans.length) melodic.forEach((t, i) => chOf.set(t, chans[i]));
    else {
      const byPatch = new Map();
      for (const t of melodic) {
        const p = t.notes.length ? t.notes[0].patch : 0;
        if (!byPatch.has(p)) byPatch.set(p, chans[byPatch.size % chans.length]);
        chOf.set(t, byPatch.get(p));
      }
    }
    const velOf = (vol) => clamp(Math.round(127 * Math.pow(10, (vol - 15) / 20)), 1, 127);
    for (const t of res.tracks) {
      const evs = [];
      evs.push({ tick: 0, order: 0, bytes: meta(0x03, textBytes(t.rhythm ? 'R (Drums)' : t.name)) });
      if (t.rhythm) {
        for (const n of t.notes) {
          const note = DRUM_TO_GM[drums[n.drum]] || 38;
          const on = Math.round(n.tick);
          evs.push({ tick: on, order: 2, bytes: [0x99, note, velOf(n.vol)] });
          evs.push({ tick: on + Math.max(1, Math.min(Math.round(n.gate), 12)), order: 1, bytes: [0x89, note, 0] });
        }
      } else {
        const ch = chOf.get(t);
        let prog = -1, pan = -1;
        for (const n of t.notes) {
          const on = Math.round(n.tick);
          const g = gmOf(n.patch);
          if (g !== prog) { evs.push({ tick: on, order: 1.5, bytes: [0xc0 | ch, g & 0x7f] }); prog = g; }
          if (n.pan !== pan) { evs.push({ tick: on, order: 1.5, bytes: [0xb0 | ch, 10, n.pan & 0x7f] }); pan = n.pan; }
          evs.push({ tick: on, order: 2, bytes: [0x90 | ch, n.note, velOf(n.vol)] });
          evs.push({ tick: Math.max(on + 1, Math.round(n.tick + n.gate)), order: 1, bytes: [0x80 | ch, n.note, 0] });
        }
        if (prog < 0) evs.push({ tick: 0, order: 1.5, bytes: [0xc0 | ch, 0] });
        evs.push({ tick: 0, order: 1.4, bytes: [0xb0 | ch, 7, 100] });
      }
      chunks.push(track(evs));
    }

    const out = [];
    const str = (s) => { for (const c of s) out.push(c.charCodeAt(0)); };
    const u32 = (v) => out.push((v >>> 24) & 0xff, (v >>> 16) & 0xff, (v >>> 8) & 0xff, v & 0xff);
    const u16 = (v) => out.push((v >> 8) & 0xff, v & 0xff);
    str('MThd'); u32(6); u16(1); u16(chunks.length); u16(TPQ);
    for (const c of chunks) { str('MTrk'); u32(c.length); for (const b of c) out.push(b); }
    return { bytes: new Uint8Array(out), errors: res.errors };
  }

  return { parse, toScore, fromMML, DRUM_TO_GM, GM_TO_DRUM };
})();
