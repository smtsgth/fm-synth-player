// 指定ディレクトリの MIDI を MML にして songs/ へ追加する (index.json に追記)。
// 使い方: node tools/add_midi_dir.mjs <list.json> <MIDI ディレクトリ> <songs ディレクトリ>
// list.json: [{ file: "x.mid", id: "出力名", group: "...", name: "..." }, ...]
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';
const root = path.join(path.dirname(fileURLToPath(import.meta.url)), '..');
const Midi = await import(root + '/output-es/Midi/index.js');
const SM = await import(root + '/output-es/Score.Model/index.js');
const [listFile, src, dst] = process.argv.slice(2);
const list = JSON.parse(fs.readFileSync(listFile, 'utf8'));
const idxPath = path.join(dst, 'index.json');
const index = JSON.parse(fs.readFileSync(idxPath, 'utf8'));
for (const m of list) {
  const bytes = Array.from(fs.readFileSync(path.join(src, m.file)));
  const r = Midi.toScore(bytes)({ maxParts: 32, keepLeadingRest: false });
  if (r.tag !== 'Right') { console.log('NG', m.id); continue; }
  const mml = SM.exportMML(r._1.score)(m.name + ' (Mutopia Project より)');
  if (Buffer.byteLength(mml) > 400000) { console.log('skip (too large)', m.id); continue; }
  fs.writeFileSync(path.join(dst, m.id + '.mml'), mml);
  const k = index.findIndex(e => e.file === m.id + '.mml');
  const e = { group: m.group, name: m.name, file: m.id + '.mml' };
  if (k >= 0) index[k] = e; else index.push(e);
}
fs.writeFileSync(idxPath, JSON.stringify(index, null, 0));
console.log('index', index.length);
