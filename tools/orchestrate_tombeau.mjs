// ラヴェル「クープランの墓」の管弦楽版を、収録済みのピアノ版 (songs/ravel-tombeau-*.mml) から作る。
//   npm run build のあとで: node tools/orchestrate_tombeau.mjs
// ラヴェル自身の管弦楽版と同じ 4 曲・似た編成にするが、楽器の割り振りはこのプロジェクトで決めたもの
// (ラヴェルの総譜を写したものではない)。音の高さと時刻はピアノ版のまま。
import { readFileSync, writeFileSync } from 'node:fs';
const root = new URL('..', import.meta.url);
const Mml = await import(new URL('output-es/Mml/index.js', root));
const SM = await import(new URL('output-es/Score.Model/index.js', root));

// 楽器: 音色番号 (GM)、定位、ビブラートの深さ、音量の加減、つなげて吹く (弾く) か
const inst = (patch, pan, mod, gain, legato) => ({ patch, pan, mod, gain, legato });
const I = {
  piccolo: inst(72, 58, 16, 0, true), flute: inst(73, 55, 24, 4, true), oboe: inst(68, 70, 24, 4, true),
  horn_en: inst(69, 72, 20, 3, true), clarinet: inst(71, 60, 12, 4, true), bassoon: inst(70, 76, 8, 3, true),
  horn: inst(60, 40, 0, 1, true), trumpet: inst(56, 86, 12, 2, true), harp: inst(46, 24, 0, 3, false),
  violin1: inst(40, 30, 28, 4, true), violin2: inst(48, 46, 0, 2, true), viola: inst(41, 82, 20, 2, true),
  cello: inst(42, 96, 24, 3, true), bass: inst(43, 108, 0, 3, true), pizz: inst(45, 50, 0, 3, false),
};

// 曲ごとの割り振り。区間は [始まる秒, 旋律, 内声, 低音, 重ねる楽器 (任意)]。楽器名の配列は同じ音を重ねる
const PIECES = [
  { src: 1, no: 1, name: 'プレリュード', sections: [
    [0, ['oboe'], 'violin2', ['cello']], [16, ['clarinet'], 'violin2', ['cello']], [32, ['flute'], 'viola', ['bassoon']],
    [48, ['oboe'], 'violin2', ['cello']], [64, ['violin1', 'flute'], 'viola', ['cello', 'bass']], [80, ['clarinet'], 'violin2', ['bassoon']],
    [96, ['horn_en'], 'viola', ['cello']], [112, ['flute'], 'violin2', ['cello']], [128, ['violin1', 'oboe'], 'horn', ['cello', 'bass']],
    [152, ['violin1', 'flute', 'harp'], 'violin2', ['cello']], [164, ['flute'], 'violin2', ['bass']]] },
  { src: 3, no: 2, name: 'フォルラーヌ', sections: [
    [0, ['violin1'], 'viola', ['pizz']], [56, ['flute'], 'violin2', ['pizz']], [104, ['oboe'], 'clarinet', ['bassoon']],
    [160, ['violin1'], 'viola', ['pizz']], [180, ['flute', 'clarinet'], 'violin2', ['cello']], [240, ['violin1'], 'viola', ['pizz']],
    [280, ['violin1', 'oboe'], 'horn', ['cello', 'bass']], [328, ['clarinet'], 'violin2', ['bassoon']], [360, ['flute'], 'violin2', ['bass']]] },
  { src: 5, no: 3, name: 'メヌエット', sections: [
    [0, ['oboe'], 'violin2', ['cello']], [48, ['flute'], 'violin2', ['cello']], [72, ['oboe'], 'viola', ['bassoon']],
    [104, ['flute', 'horn_en'], 'clarinet', ['bassoon']], [136, ['clarinet', 'horn_en'], 'horn', ['cello']],
    [152, ['violin1', 'trumpet', 'flute'], 'horn', ['cello', 'bass']], [168, ['flute', 'horn_en'], 'clarinet', ['bassoon']],
    [192, ['oboe'], 'violin2', ['cello']], [232, ['violin1'], 'viola', ['cello']], [272, ['flute'], 'violin2', ['bass']]] },
  { src: 4, no: 4, name: 'リゴードン', sections: [
    [0, ['violin1', 'trumpet', 'piccolo'], 'horn', ['cello', 'bassoon', 'bass']],
    [72, ['oboe'], 'pizz', ['pizz']], [104, ['horn_en'], 'pizz', ['pizz']], [128, ['flute'], 'pizz', ['bass']], [144, ['oboe'], 'pizz', ['pizz']],
    [168, ['violin1', 'trumpet', 'piccolo'], 'horn', ['cello', 'bassoon', 'bass']]] },
];

const ONSET = 2; // このティック差までは、同時に鳴り始めた音とみなす
const LEGATO_GAP = 24; // 次の音までこれより短いすきまは、つなげる
const HARP_FROM = 86; // これより高い内声は、ハープも重ねる
const BASS_BELOW = 55; // いちばん低い音がこれより低ければ低音、そうでなければ内声
const LETTERS = 'ABCDEFGHIJKLMNOPQSTUVWXYZ';
// 重なる音を分けるパートの数の上限 (書いていない楽器は 1)。合わせて 25 以下にする
const LANES = { harp: 2, violin1: 2, violin2: 3, viola: 2, cello: 2, clarinet: 2, horn: 2, pizz: 3 };

for (const piece of PIECES) {
  const text = readFileSync(new URL(`songs/ravel-tombeau-${piece.src}.mml`, root), 'utf8');
  const song = Mml.compile(text);
  if (song.errors.length || song.tempos.length !== 1) throw new Error('ピアノ版が想定と違う: ' + piece.src);
  const base = SM.importMML(text).score;
  const secPerTick = Mml.secPerTick(song.tempos[0].bpm);
  const notes = song.tracks.flatMap((t) => t.notes).sort((a, b) => a.tick - b.tick || a.note - b.note);

  // 同時に鳴り始めた音ごとに、いちばん上を旋律、低いいちばん下の音を低音、残りを内声にする
  const groups = [];
  for (const n of notes) {
    const g = groups[groups.length - 1];
    if (g && n.tick - g[0].tick <= ONSET) g.push(n); else groups.push([n]);
  }
  const played = new Map(); // 楽器名 → 音の列
  const give = (name, n, level) => {
    if (!played.has(name)) played.set(name, []);
    const vol = Math.max(1, Math.min(15, n.vol + I[name].gain + level));
    played.get(name).push({ tick: n.tick, len: Math.max(1, Math.round(n.gate)), note: n.note, vol });
  };
  for (const g of groups) {
    const sec = g[0].tick * secPerTick;
    const [, melody, inner, low] = piece.sections.findLast((s) => s[0] <= sec);
    const sorted = [...g].sort((a, b) => a.note - b.note);
    const top = sorted[sorted.length - 1];
    const bottom = sorted[0];
    const hasBass = bottom.note < BASS_BELOW && bottom !== top;
    if (top.note < BASS_BELOW) for (const name of low) give(name, top, 0);
    else for (const name of melody) give(name, top, 1);
    for (const n of sorted.slice(0, -1)) {
      if (hasBass && n === bottom) { for (const name of low) give(name, n, name === 'bass' ? -1 : 0); }
      else { give(inner, n, inner === 'horn' ? -2 : -1); if (n.note >= HARP_FROM) give('harp', n, -1); }
    }
  }

  // 楽器ごとに、同じ時刻の音は和音にまとめ、重なる音は別のパート (A, B, …) に分ける
  const parts = [];
  for (const [name, list] of [...played].sort((a, b) => Object.keys(I).indexOf(a[0]) - Object.keys(I).indexOf(b[0]))) {
    const it = I[name];
    list.sort((a, b) => a.tick - b.tick || a.note - b.note);
    const chords = [];
    for (const n of list) {
      const c = chords[chords.length - 1];
      if (c && c.tick === n.tick) { if (!c.notes.some((m) => m.note === n.note)) c.notes.push(n); }
      else chords.push({ tick: n.tick, notes: [n] });
    }
    const lanes = [];
    for (const c of chords) {
      c.len = Math.max(...c.notes.map((n) => n.len));
      let lane = lanes.find((l) => l.end <= c.tick);
      if (!lane) {
        // 空きがなければ LANES の本数まで増やし、それ以上は、いちばん早く終わるパートの前の音を切る
        if (lanes.length < (LANES[name] ?? 1)) lanes.push((lane = { end: 0, chords: [] }));
        else {
          lane = lanes.reduce((x, y) => (x.end <= y.end ? x : y));
          const prev = lane.chords[lane.chords.length - 1];
          prev.len = c.tick - prev.tick;
        }
      }
      const prev = lane.chords[lane.chords.length - 1];
      if (it.legato && prev && c.tick - (prev.tick + prev.len) < LEGATO_GAP) prev.len = c.tick - prev.tick;
      lane.chords.push(c);
      lane.end = c.tick + c.len;
    }
    for (const lane of lanes) {
      const partName = LETTERS[parts.length];
      if (!partName) throw new Error('パートが多すぎる');
      const vols = lane.chords.map((c) => c.notes[0].vol).sort((a, b) => a - b);
      const vol = vols[vols.length >> 1];
      parts.push({
        name: partName, rhythm: false, patch: it.patch, vol, pan: it.pan, modDepth: it.mod, q: 8, clef: 'auto', label: name,
        notes: lane.chords.filter((c) => c.len > 0).flatMap((c) => c.notes.map((n) => ({
          id: 0, tick: c.tick, len: c.len, note: n.note, drum: -1, vol: n.vol === vol ? -1 : n.vol, patch: -1, pan: -1, modDepth: -1, q: -1, slur: false,
        }))),
      });
    }
  }
  const score = { meter: base.meter, key: base.key, tempos: song.tempos, endTick: song.endTick, parts };
  const title = `クープランの墓 管弦楽版 第 ${piece.no} 曲 ${piece.name} (chiptune.app の MIDI より)`;
  const header = `; ピアノ版 (ravel-tombeau-${piece.src}.mml) から tools/orchestrate_tombeau.mjs で編成した。ラヴェルの総譜の写しではない\n` +
    parts.map((p) => `; ${p.name}: ${p.label}`).join('\n') + '\n';
  const out = SM.exportMML(score)(title).replace(/^A /m, header + 'A ');
  writeFileSync(new URL(`songs/ravel-tombeau-orch-${piece.no}.mml`, root), out);

  // 確かめる: 書き出した MML がエラーなく読めて、ピアノ版の音の高さと時刻がすべて含まれること
  const made = Mml.compile(out);
  const have = new Set(made.tracks.flatMap((t) => t.notes).map((n) => n.tick + ':' + n.note));
  const lost = notes.filter((n) => !have.has(n.tick + ':' + n.note)).length;
  console.log(piece.name, 'パート', parts.length, '音', have.size, '欠けた音', lost, '/', notes.length, 'エラー', made.errors.length, made.errors.slice(0, 3), '長さ', made.duration.toFixed(0), '秒 (ピアノ版', song.duration.toFixed(0), ')', Math.round(out.length / 1024), 'KB');
}

// 曲一覧に、ピアノ版の後ろへ登録する
const indexUrl = new URL('songs/index.json', root);
const index = JSON.parse(readFileSync(indexUrl, 'utf8')).filter((e) => !e.file.startsWith('ravel-tombeau-orch-'));
const at = index.findLastIndex((e) => e.file.startsWith('ravel-tombeau-')) + 1;
index.splice(at, 0, ...PIECES.map((p) => ({
  group: 'ラヴェル 名曲', name: `クープランの墓 管弦楽版 第 ${p.no} 曲 ${p.name}`, file: `ravel-tombeau-orch-${p.no}.mml`,
  reading: `くーぷらんのはか かんげんがくばん だい ${p.no} きょく ${p.name} らべる`.replace(/[ァ-ン]/g, (c) => String.fromCharCode(c.charCodeAt(0) - 0x60)),
  composer: 'ラヴェル',
})));
writeFileSync(indexUrl, JSON.stringify(index));
