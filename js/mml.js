/*
 * mml.js — MML (Music Macro Language) パーサ
 *
 * 書式: 行頭にトラック名 + 空白 + MML。同じトラック名の行は連結される。
 *       トラック名は大文字 1 文字 + 数字 (省略可)。例: A, B, Q, A2, C10。R だけはリズムトラック。
 *       メロディのトラックは 32 個まで。ボイスは最初に出てきた順に、トラックの最大同時発音数 (和音の音数) ぶん割り当てる。
 *       ';' 以降はコメント。トラック名のない行は直前のトラック (最初なら A) の続き。
 *       '#' で始まる行は無視される (楽譜エディタ用の "#meter 3/4" などの指定に使う)。
 *
 * リズムトラック R: 大文字 1 文字がドラム 1 種類。並べて書くと同時に鳴る (例 "BH8 H8 SH8 H8")
 *   B バスドラム / S スネア / H クローズハイハット / O オープンハイハット / C クラッシュ / Y ライド
 *   T ハイタム / M ミッドタム / L ロータム / P クラップ / W リムショット / K カウベル
 *   F フロアタム / G ハイコンガ / U ローコンガ / N タンバリン / X シェイカー / Q クラベス
 *   H と O は同じボイスなので、クローズがオープンの余韻を止める。
 *
 * 和音: 'ceg'4 のように ' で囲んだ音を同時に鳴らす。中の > < o はその和音の中だけで有効。
 *   'ceg'4&8 や 'ceg'4&'ceg'8 でタイ。
 *
 * MML.compile(text) → { tracks, events, duration, bpm, tempos, endTick, toSec, errors }
 *   events: 時刻 (秒) 順に並んだ {time, type:'on'|'off', v, note, gain, pan, patch, drum, track}
 *   tracks: {name, rhythm, notes:[{tick, len, gate, note|drum, vol, gain, patch, pan, legato, lane}], voice, lanes}
 *   ドラムのイベントは note / patch / pan の代わりに drum (DRUMS の何番目か) を持つ。
 */
const MML = (() => {
  const TPQ = 48;            // 4 分音符あたりのティック数
  const WHOLE = TPQ * 4;
  const MAX_TRACKS = 32;
  const MELODIC_VOICES = 112;   // メロディ用のボイス 0〜111 (和音の分も含む)
  const NOTE_OFFS = { c: 0, d: 2, e: 4, f: 5, g: 7, a: 9, b: 11 };
  const MAX_EXPANDED = 2000000;
  const RHYTHM = 'R';
  const DRUMS = 'BSHOCYTMLPWKFGUNXQ';
  const DRUM_VOICE_BASE = MELODIC_VOICES; // ドラム用のボイス 112〜128
  const DRUM_VOICE = { B: 0, S: 1, H: 2, O: 2, C: 3, Y: 4, T: 5, M: 6, L: 7, P: 8, W: 9, K: 10, F: 11, G: 12, U: 13, N: 14, X: 15, Q: 16 };
  const MAX_CHORD = 16;

  const volToGain = (v) => (v <= 0 ? 0 : Math.pow(10, (-(15 - v) * 2) / 20)); // 1 段 2 dB

  function splitTracks(text, errors) {
    const tracks = new Map();
    let last = null;
    text.split(/\r?\n/).forEach((raw, li) => {
      const line = raw.replace(/;.*$/, '');
      if (!line.trim() || /^\s*(#|\/\/)/.test(line)) return;
      const m = /^\s*([A-Z]\d*)(?:\s+|$)(.*)$/.exec(line);
      let name, body;
      if (m) {
        name = m[1];
        body = m[2];
      } else {
        name = last || 'A'; // トラック名のない行は直前のトラック (最初なら A) の続き
        body = line;
      }
      if (!tracks.has(name) && name !== RHYTHM && [...tracks.keys()].filter((k) => k !== RHYTHM).length >= MAX_TRACKS) {
        errors.push(`${li + 1}行目: メロディのトラックは ${MAX_TRACKS} 個までです (${name} は無視します)`);
        return;
      }
      tracks.set(name, (tracks.get(name) || '') + ' ' + body);
      last = name;
    });
    return tracks;
  }

  // [ ... ]n のループを展開する。':' は最終回にそこで抜ける。
  function expandLoops(src, track, errors) {
    let i = 0;
    let total = 0;
    function seq(inLoop) {
      const parts = [''];
      while (i < src.length) {
        const ch = src[i];
        if (ch === '[') {
          i++;
          const body = seq(true);
          const m = /\d+/y;
          m.lastIndex = i;
          const r = m.exec(src);
          let count = 2;
          if (r) { count = parseInt(r[0], 10); i = m.lastIndex; }
          // 繰り返しの境目に空白を入れる (リズムトラックで "…H" と "B…" がつながって 1 打にならないように)
          let out = ' ';
          for (let k = 0; k < count; k++) {
            out += body[0];
            if (k < count - 1) out += body.slice(1).join('');
            out += ' ';
            total += out.length;
            if (total > MAX_EXPANDED) throw new Error(`トラック${track}: ループの展開結果が大きすぎます`);
          }
          parts[parts.length - 1] += out;
        } else if (ch === ']') {
          if (!inLoop) { errors.push(`トラック${track}: 対応する '[' のない ']' があります`); i++; continue; }
          i++;
          return parts;
        } else if (ch === ':' && inLoop) {
          parts.push('');
          i++;
        } else {
          parts[parts.length - 1] += ch;
          i++;
        }
      }
      if (inLoop) errors.push(`トラック${track}: ']' が閉じられていません`);
      return parts;
    }
    return seq(false).join('');
  }

  function compileTrack(name, src, tempos, errors) {
    const s = expandLoops(src, name, errors);
    const notes = [];
    let i = 0, tick = 0, oct = 4, len = WHOLE / 4, vol = 12, patch = 0, pan = 64, q = 7, trans = 0;
    let errCount = 0;
    const err = (msg) => { if (errCount++ < 5) errors.push(`トラック${name}: ${msg}`); };

    const RE_UINT = /\d+(\.\d+)?/y;
    const RE_INT = /[+-]?\d+/y;
    const readUInt = () => { RE_UINT.lastIndex = i; const m = RE_UINT.exec(s); if (!m) return null; i = RE_UINT.lastIndex; return parseFloat(m[0]); };
    const readInt = () => { RE_INT.lastIndex = i; const m = RE_INT.exec(s); if (!m) return null; i = RE_INT.lastIndex; return parseInt(m[0], 10); };
    const skipWs = () => { while (i < s.length && /[\s|]/.test(s[i])) i++; };

    // 音長: 数字 (n 分音符) / %数字 (ティック) / 省略時は既定値。続く '.' は付点
    function readLength(def) {
      let t;
      if (s[i] === '%') {
        i++;
        const n = readUInt();
        t = n == null ? def : n;
      } else {
        const n = readUInt();
        if (n == null) t = def;
        else if (n <= 0) { err('音長 0 は使えません'); t = def; }
        else t = WHOLE / n;
      }
      let d = t;
      while (s[i] === '.') { i++; d /= 2; t += d; }
      return t;
    }
    function readPitch(letter) {
      let semi = NOTE_OFFS[letter];
      for (;;) {
        if (s[i] === '+' || s[i] === '#') { semi++; i++; }
        else if (s[i] === '-') { semi--; i++; }
        else break;
      }
      return (oct + 1) * 12 + semi + trans;
    }

    // ' の直後から閉じ ' までを読んで音程の配列 (低い順) を返す。中のオクターブ指定は和音の中だけ
    function readChord() {
      const saveOct = oct;
      const out = [];
      while (i < s.length && s[i] !== "'") {
        const ch = s[i].toLowerCase();
        i++;
        if (/\s/.test(ch)) continue;
        if (ch in NOTE_OFFS) { const m = readPitch(ch); if (!out.includes(m)) out.push(m); readUInt(); continue; }
        if (ch === '>') { oct = Math.min(8, oct + 1); continue; }
        if (ch === '<') { oct = Math.max(0, oct - 1); continue; }
        if (ch === 'o') { const n = readUInt(); if (n != null) oct = Math.min(8, Math.max(0, n | 0)); continue; }
        err(`和音の中では使えない文字 '${ch}' があります`);
      }
      if (s[i] !== "'") { err("和音の ' が閉じられていません"); oct = saveOct; return null; }
      i++;
      oct = saveOct;
      if (!out.length) return null;
      out.sort((a, b) => a - b);
      if (out.length > MAX_CHORD) { err(`和音は ${MAX_CHORD} 音までです`); out.length = MAX_CHORD; }
      return out;
    }

    const rhythm = name === RHYTHM;
    while (i < s.length) {
      const raw = s[i];
      const c = raw.toLowerCase();
      if (/[\s|]/.test(c)) { i++; continue; }
      if (rhythm && raw >= 'A' && raw <= 'Z') {
        // ドラム: 続けて書いた大文字は同時に鳴らし、その後の音長だけ進む
        const hits = [];
        while (i < s.length && s[i] >= 'A' && s[i] <= 'Z') {
          const k = DRUMS.indexOf(s[i]);
          if (k < 0) err(`不明なドラム '${s[i]}' (使えるのは ${DRUMS.split('').join(' ')})`);
          else if (!hits.includes(k)) hits.push(k);
          i++;
        }
        const dur = readLength(len);
        if (vol > 0) for (const k of hits) notes.push({ tick, gate: dur, len: dur, drum: k, gain: volToGain(vol), vol });
        tick += dur;
        continue;
      }
      i++;
      if (rhythm && c in NOTE_OFFS) {
        err(`リズムトラックでは音符 '${raw}' は使えません (ドラムは大文字)`);
        readLength(len);
        continue;
      }
      if (c in NOTE_OFFS) {
        const midi = readPitch(c);
        let dur = readLength(len);
        let legato = false;
        // タイ / スラー: '&' の後が音長ならタイ、同じ音ならタイ、違う音ならスラー (レガート)
        for (;;) {
          const save = i;
          skipWs();
          if (s[i] !== '&' && s[i] !== '^') { i = save; break; }
          i++;
          skipWs();
          const nc = (s[i] || '').toLowerCase();
          if (/[\d%.]/.test(nc)) { dur += readLength(len); continue; }
          if (nc in NOTE_OFFS) {
            const back = i;
            i++;
            const m2 = readPitch(nc);
            if (m2 === midi) { dur += readLength(len); continue; }
            i = back;
            legato = true;
          }
          break;
        }
        if (vol > 0 && midi >= 0 && midi < 128) {
          const gate = legato ? dur : Math.max(1, (dur * q) / 8);
          notes.push({ tick, gate, len: dur, note: midi, gain: volToGain(vol), vol, patch, pan, legato, lane: 0 });
        } else if (midi < 0 || midi >= 128) {
          err(`音域外の音があります (${midi})`);
        }
        tick += dur;
        continue;
      }
      if (c === "'") {
        if (rhythm) { err("リズムトラックでは和音 ' ' は使えません"); while (i < s.length && s[i] !== "'") i++; i++; continue; }
        const pitches = readChord();
        if (pitches == null) continue;
        let dur = readLength(len);
        // タイ: &長さ / &'同じ和音'
        for (;;) {
          const save = i;
          skipWs();
          if (s[i] !== '&' && s[i] !== '^') { i = save; break; }
          i++;
          skipWs();
          if (/[\d%.]/.test(s[i] || '')) { dur += readLength(len); continue; }
          if (s[i] === "'") {
            const back = i;
            i++;
            const p2 = readChord();
            if (p2 && p2.length === pitches.length && p2.every((m, k) => m === pitches[k])) { dur += readLength(len); continue; }
            i = back;
          }
          break;
        }
        if (vol > 0) {
          pitches.forEach((midi, lane) => {
            if (midi < 0 || midi >= 128) { err(`音域外の音があります (${midi})`); return; }
            notes.push({ tick, gate: Math.max(1, (dur * q) / 8), len: dur, note: midi, gain: volToGain(vol), vol, patch, pan, legato: false, lane });
          });
        }
        tick += dur;
        continue;
      }
      switch (c) {
        case 'r': {
          tick += readLength(len);
          for (;;) {
            const save = i;
            skipWs();
            if ((s[i] === '&' || s[i] === '^') && /[\d%.]/.test(s[i + 1] || '')) { i++; tick += readLength(len); }
            else { i = save; break; }
          }
          break;
        }
        case 'o': { const n = readUInt(); if (n == null) err("'o' の後に数字が必要です"); else oct = Math.min(8, Math.max(0, n | 0)); break; }
        case '>': oct = Math.min(8, oct + 1); break;
        case '<': oct = Math.max(0, oct - 1); break;
        case 'l': {
          if (!/[\d%]/.test(s[i] || '')) { err("'l' の後に音長が必要です"); break; }
          len = readLength(len);
          break;
        }
        case 't': {
          const n = readUInt();
          if (n == null) err("'t' の後にテンポが必要です");
          else tempos.push({ tick, bpm: Math.min(400, Math.max(20, n)) });
          break;
        }
        case 'v': { const n = readUInt(); if (n == null) err("'v' の後に数字が必要です"); else vol = Math.min(15, Math.max(0, n | 0)); break; }
        case '(': { const n = readUInt(); vol = Math.max(0, vol - (n == null ? 1 : n | 0)); break; }
        case ')': { const n = readUInt(); vol = Math.min(15, vol + (n == null ? 1 : n | 0)); break; }
        case '@': { const n = readUInt(); if (n == null) err("'@' の後に音色番号が必要です"); else patch = n | 0; break; }
        case 'q': { const n = readUInt(); if (n == null) err("'q' の後に数字が必要です"); else q = Math.min(8, Math.max(1, n)); break; }
        case 'p': { const n = readUInt(); if (n == null) err("'p' の後に数字が必要です"); else pan = Math.min(127, Math.max(0, n | 0)); break; }
        case 'k': { const n = readInt(); if (n == null) err("'k' の後に数字が必要です"); else trans = n; break; }
        default:
          err(`不明なコマンド '${raw}'`);
      }
    }
    let lanes = 1;
    for (const n of notes) if (n.lane != null && n.lane + 1 > lanes) lanes = n.lane + 1;
    return { name, notes, endTick: tick, lanes };
  }

  function makeTempoMap(tempos) {
    const list = tempos.slice().sort((a, b) => a.tick - b.tick);
    if (!list.length || list[0].tick > 0) list.unshift({ tick: 0, bpm: 120 });
    const segs = [];
    let sec = 0;
    for (let k = 0; k < list.length; k++) {
      const t = list[k];
      if (segs.length && segs[segs.length - 1].tick === t.tick) segs.pop();
      if (segs.length) {
        const p = segs[segs.length - 1];
        sec = p.sec + (t.tick - p.tick) * p.spt;
      }
      segs.push({ tick: t.tick, sec, spt: 60 / (t.bpm * TPQ), bpm: t.bpm });
    }
    const toSec = (tick) => {
      let seg = segs[0];
      for (let k = 1; k < segs.length && segs[k].tick <= tick; k++) seg = segs[k];
      return seg.sec + (tick - seg.tick) * seg.spt;
    };
    return { toSec, bpm: segs[0].bpm, segs };
  }

  function compile(text) {
    const errors = [];
    const tempos = [];
    const srcs = splitTracks(text, errors);
    const tracks = [];
    let voice = 0;
    for (const [name, src] of srcs.entries()) { // 最初に出てきた順。ボイスもこの順に割り当てる
      try {
        const t = compileTrack(name, src, tempos, errors);
        t.rhythm = name === RHYTHM;
        if (t.rhythm) t.voice = -1;
        else {
          // トラックの同時発音数ぶんのボイスを割り当てる。足りなければ和音の上の音から削る
          const avail = MELODIC_VOICES - voice;
          if (avail <= 0) { errors.push(`トラック${name}: ボイスが足りないため鳴らせません (和音の音数を減らしてください)`); t.notes = []; t.lanes = 0; }
          else if (t.lanes > avail) {
            errors.push(`トラック${name}: ボイスが足りないため和音の上の音を省きます`);
            t.notes = t.notes.filter((n) => n.lane < avail);
            t.lanes = avail;
          }
          t.voice = voice;
          voice += t.lanes;
        }
        tracks.push(t);
      } catch (e) {
        errors.push(e.message);
      }
    }
    const map = makeTempoMap(tempos);
    const events = [];
    let endTick = 0;
    for (const t of tracks) {
      endTick = Math.max(endTick, t.endTick);
      for (const n of t.notes) {
        if (n.drum != null) {
          const v = DRUM_VOICE_BASE + DRUM_VOICE[DRUMS[n.drum]];
          events.push({ time: map.toSec(n.tick), type: 'on', v, drum: n.drum, gain: n.gain, track: t.name });
          events.push({ time: map.toSec(n.tick + n.gate), type: 'off', v, drum: n.drum, track: t.name });
          continue;
        }
        const v = t.voice + (n.lane || 0);
        events.push({ time: map.toSec(n.tick), type: 'on', v, note: n.note, gain: n.gain, pan: n.pan, patch: n.patch, track: t.name });
        events.push({ time: map.toSec(n.tick + n.gate), type: 'off', v, note: n.note, track: t.name });
      }
    }
    events.sort((a, b) => a.time - b.time || (a.type === 'off' ? 0 : 1) - (b.type === 'off' ? 0 : 1));
    return {
      tracks, events, duration: map.toSec(endTick), bpm: map.bpm, errors,
      tempos: map.segs.map((g) => ({ tick: g.tick, bpm: g.bpm })), endTick, toSec: map.toSec,
    };
  }

  return { compile, TPQ, DRUMS, DRUM_VOICE, DRUM_VOICE_BASE, MAX_TRACKS, MELODIC_VOICES };
})();
