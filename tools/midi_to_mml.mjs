// MIDI → MML (アプリの MIDI 読み込みと同じ変換)。
// 使い方: node tools/midi_to_mml.mjs <MIDI と manifest.json のあるディレクトリ> <出力ディレクトリ (songs)>
// 先に `npm run build` で output-es/ を作っておくこと。manifest.json の id ごとに <id>.mml を作り、
// songs/index.json に { group, name, file } の一覧を書く。
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';

const root = path.join(path.dirname(fileURLToPath(import.meta.url)), '..');
const Midi = await import(root + '/output-es/Midi/index.js');
const SM = await import(root + '/output-es/Score.Model/index.js');
const [src, dst] = process.argv.slice(2);
fs.mkdirSync(dst, { recursive: true });
const manifest = JSON.parse(fs.readFileSync(path.join(src, 'manifest.json'), 'utf8'));
const seen = new Set();
const index = [];
for (const m of manifest) {
  if (seen.has(m.id)) continue;
  seen.add(m.id);
  const bytes = Array.from(fs.readFileSync(path.join(src, m.id + '.mid')));
  const r = Midi.toScore(bytes)({ maxParts: 32, keepLeadingRest: false });
  if (r.tag !== 'Right') { console.log('NG', m.id, JSON.stringify(r).slice(0, 80)); continue; }
  const score = r._1.score;
  const mml = SM.exportMML(score)(m.name + ' (music21 コーパスより)');
  fs.writeFileSync(path.join(dst, m.id + '.mml'), mml);
  if (Buffer.byteLength(mml) > 400000) { console.log('skip (too large)', m.id); fs.unlinkSync(path.join(dst, m.id + '.mml')); continue; }
  index.push({ group: m.group, name: m.name, file: m.id + '.mml' });
}
fs.writeFileSync(path.join(dst, 'index.json'), JSON.stringify(index, null, 0));
console.log('songs', index.length, '');
