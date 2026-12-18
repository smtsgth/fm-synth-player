// MIDI → MML (アプリの MIDI 読み込みと同じ変換) をして songs/ に置く。
// 使い方: node tools/midi_to_mml.mjs <一覧.json> <MIDI のディレクトリ> <出力ディレクトリ (songs)> [--reset] [--credit "出典の文言"]
//   一覧.json: [{ id, name, group, file?, credit? }, ...]  (file を省くと <id>.mid、credit を省くと --credit の文言)
//   songs/index.json には { group, name, file } を足す (同じ曲は置き換え)。--reset なら index.json を作り直す。
// 先に `npm run build` で output-es/ を作っておくこと。
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';
import { spawnSync } from 'child_process';

const root = path.join(path.dirname(fileURLToPath(import.meta.url)), '..');
const Midi = await import(root + '/output-es/Midi/index.js');
const SM = await import(root + '/output-es/Score.Model/index.js');

const args = process.argv.slice(2);
const flag = (name) => args.includes(name);
const option = (name, d) => (args.includes(name) ? args[args.indexOf(name) + 1] : d);
const [listFile, src, dst] = args.filter((a, i) => !a.startsWith('--') && !(i > 0 && args[i - 1] === '--credit'));
if (!listFile || !src || !dst) {
  console.error('使い方: node tools/midi_to_mml.mjs <一覧.json> <MIDI のディレクトリ> <出力ディレクトリ> [--reset] [--credit "出典"]');
  process.exit(1);
}
const defaultCredit = option('--credit', '');
const maxBytes = 400000; // これより大きい MML は読み込みに耐えないので入れない

fs.mkdirSync(dst, { recursive: true });
const indexPath = path.join(dst, 'index.json');
const index = !flag('--reset') && fs.existsSync(indexPath) ? JSON.parse(fs.readFileSync(indexPath, 'utf8')) : [];
const seen = new Set();
for (const m of JSON.parse(fs.readFileSync(listFile, 'utf8'))) {
  if (seen.has(m.id)) continue; // 同じ id は最初の 1 つだけ
  seen.add(m.id);
  const bytes = Array.from(fs.readFileSync(path.join(src, m.file || m.id + '.mid')));
  const r = Midi.toScore(bytes)({ maxParts: 32, keepLeadingRest: false });
  if (r.tag !== 'Right') { console.log('NG', m.id, JSON.stringify(r).slice(0, 80)); continue; }
  const credit = m.credit ?? defaultCredit;
  const mml = SM.exportMML(r._1.score)(credit ? `${m.name} (${credit})` : m.name);
  if (Buffer.byteLength(mml) > maxBytes) { console.log('skip (too large)', m.id); continue; }
  fs.writeFileSync(path.join(dst, m.id + '.mml'), mml);
  const entry = { group: m.group, name: m.name, file: m.id + '.mml' };
  const k = index.findIndex((e) => e.file === entry.file);
  if (k >= 0) index[k] = { ...index[k], ...entry }; else index.push(entry);
}
fs.writeFileSync(indexPath, JSON.stringify(index));
console.log('songs', index.length);
// 出典の一覧 (CREDITS.md と画面のダイアログ) も作り直す
spawnSync('python3', [path.join(path.dirname(fileURLToPath(import.meta.url)), 'make_credits.py')], { stdio: 'inherit' });
