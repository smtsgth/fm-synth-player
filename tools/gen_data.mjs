// =====================================================================================================================
// 分けて置いたデータ (内蔵曲・アイコン) を、アプリに取り込める形にまとめるスクリプト
// =====================================================================================================================
//
// 【何をするか】 npm run build の途中で実行し、次の 2 つを output-es/ に書き出す。
//   output-es/builtin-songs.js  src/Songs/index.json と src/Songs/*.mml をまとめたもの (src/Songs.js が取り込む)
//   output-es/icons-data.js     src/Icons.json をまとめたもの (src/Icons.js が取り込む)
// どちらも dist/app.js の中に入るので、実行時にファイルを読みに行くことはない (index.html を直接開いても動く)。
//
// 曲のファイルが無い・曲名が重複している・アイコン名を取り違えた、などの書き間違いは、ここで止めて知らせる
// (データはコンパイラが調べてくれないため)。
// =====================================================================================================================
import { mkdirSync, readdirSync, readFileSync, writeFileSync } from 'node:fs';

const root = new URL('../', import.meta.url);
const file = (p) => new URL(p, root);
// 改行は LF にそろえる (Windows で編集すると CR+LF になることがある)
const readText = (p) => readFileSync(file(p), 'utf8').replace(/\r\n?/g, '\n');
const fail = (message) => {
  console.error('gen_data: ' + message);
  process.exit(1);
};
const readJson = (p) => {
  try {
    return JSON.parse(readText(p));
  } catch (e) {
    return fail(`${p} を読めません: ${e.message}`);
  }
};
const write = (p, value) => writeFileSync(file(p), `export default ${JSON.stringify(value)};\n`);
mkdirSync(file('output-es/'), { recursive: true });

// ---- 内蔵曲
// src/Songs.purs がその場で組み立てる曲 (一覧では "file" の代わりに "make" で指定する)
const MAKERS = ['allPatchesTour', 'extPatchesTour'];
const names = new Set();
const used = new Set();
const songs = readJson('src/Songs/index.json').map((s, i) => {
  const where = `src/Songs/index.json の ${i + 1} 曲目 (${s.name})`;
  for (const key of ['group', 'name', 'reading', 'composer']) {
    if (typeof s[key] !== 'string') fail(`${where}: "${key}" がありません`);
  }
  if (names.has(s.name)) fail(`${where}: 曲名が重複しています`);
  names.add(s.name);
  const { group, name, reading, composer } = s;
  if (s.make !== undefined) {
    if (!MAKERS.includes(s.make)) fail(`${where}: "make" は ${MAKERS.join(' か ')} です`);
    return { group, name, mml: '', make: s.make, reading, composer };
  }
  if (typeof s.file !== 'string') fail(`${where}: "file" がありません`);
  used.add(s.file);
  let mml = '';
  try {
    mml = readText('src/Songs/' + s.file);
  } catch {
    fail(`${where}: src/Songs/${s.file} がありません`);
  }
  return { group, name, mml, make: '', reading, composer };
});
for (const f of readdirSync(file('src/Songs/'))) {
  if (f.endsWith('.mml') && !used.has(f)) fail(`src/Songs/${f} が index.json に載っていません`);
}
write('output-es/builtin-songs.js', songs);

// ---- アイコン
const data = readJson('src/Icons.json');
const isLayer = (l) => typeof l.d === 'string' && typeof l.fill === 'string' && typeof l.stroke === 'string' && typeof l.w === 'number';
const icons = Object.entries(data.icons).map(([name, layers]) => {
  if (!layers.every(isLayer)) fail(`src/Icons.json の "${name}": 層には "d" "fill" "stroke" (文字列) と "w" (数) が必要です`);
  return { name, layers };
});
for (const key of ['family', 'gm', 'drums']) {
  for (const name of data[key]) if (!data.icons[name]) fail(`src/Icons.json の "${key}" にある "${name}" の図形がありません`);
}
write('output-es/icons-data.js', { icons, family: data.family, gm: data.gm, drums: data.drums });
