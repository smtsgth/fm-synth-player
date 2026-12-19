#!/usr/bin/env python3
"""songs/ の曲の出典を集めて、CREDITS.md と画面の「曲の出典」ダイアログの曲数を作り直す。

出典は各 MML の先頭コメント「(… より)」から判定する (midi_to_mml.mjs の --credit が書く)。
midi_to_mml.mjs の最後に自動で呼ばれる。手で実行するには: python3 tools/make_credits.py
"""
import collections, json, os, re, sys

root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
songs = os.path.join(root, 'songs')
index = json.load(open(os.path.join(songs, 'index.json'), encoding='utf8'))

# 出典名 → (見出し, 説明, リンク, 権利)
SOURCES = {
    'music21 コーパス': ('music21 コーパス', 'バッハの 4 声のコラール、弦楽四重奏曲、歌曲など',
        'https://github.com/cuthbertLab/music21',
        'music21 は「各曲は米国で著作権が切れているか、利用を許諾されたもの」としている。商用利用に制限のある符号化が含まれる場合があり、詳細は music21 の `corpus/license.txt` を参照'),
    'Mutopia Project': ('Mutopia Project', 'バッハのインヴェンション、シンフォニア (定位つき版を含む)、平均律クラヴィーア曲集、オルガン曲 (コラール前奏曲など)、ヘンデルのオルガン曲',
        'https://www.mutopiaproject.org/',
        'パブリックドメイン (各曲の個別ライセンスは Mutopia の曲ページで確認できる)'),
}

def source_of(e):
    text = open(os.path.join(songs, e['file']), encoding='utf8').read()
    m = re.search(r'\(([^()]*?)\s*より\)', text)
    if m:
        for k in SOURCES:
            if k.split(' ')[0] in m.group(1):
                return k
        return m.group(1)
    return '不明'

groups = collections.defaultdict(list)
counts = collections.Counter()
for e in index:
    s = source_of(e)
    counts[s] += 1
    groups[(s, e['group'])].append(e)

o = ['# 外部から取り込んだ曲の出典\n',
     f'`songs/` の曲 (全 {len(index)} 曲) の出典と権利についての一覧です。'
     'このファイルは `tools/make_credits.py` が作ります (手で直さないでください)。\n',
     '## 出典\n', '| 出典 | 曲数 | 内容 | ライセンス・権利 |', '|---|---|---|---|']
for k, (title, desc, url, rights) in SOURCES.items():
    o.append(f'| [{title}]({url}) | {counts[k]} | {desc} | {rights} |')
for k in counts:
    if k not in SOURCES:
        o.append(f'| {k} | {counts[k]} | | (要確認) |')
o += ['| 本アプリ内蔵曲 | | `src/Songs/` の内蔵曲 | 名曲の主題の抜粋などをこのプロジェクトで入力したもの |\n',
      '## 取り込まなかったもの\n',
      '- suzumidi.com の MIDI: 「鈴ちゃんの許可なしで再配布しないでください」とあるため取り込んでいない。',
      '- IMSLP の平均律連弾版: 一度取り込んだが、方針により `songs/` と git 履歴から削除した。\n',
      '## 曲ごとの一覧\n']
for (s, g), es in sorted(groups.items()):
    o.append(f'### {g} — {s} ({len(es)} 曲)\n')
    o.append('| 曲名 | ファイル |\n|---|---|')
    o += [f"| {e['name']} | `songs/{e['file']}` |" for e in es]
    o.append('')
open(os.path.join(root, 'CREDITS.md'), 'w', encoding='utf8').write('\n'.join(o))

# 画面のダイアログ (index.html の目印の間)
h = []
for k, (title, desc, url, rights) in SOURCES.items():
    if counts[k]:
        h.append(f'        <h3>{title} ({counts[k]} 曲)</h3>\n'
                 f'        <p>{desc}。<a href="{url}" target="_blank" rel="noopener">{title}</a> の楽譜データから変換しました。{rights.replace("`", "")}。</p>')
for k in counts:
    if k not in SOURCES:
        h.append(f'        <h3>{k} ({counts[k]} 曲)</h3>\n        <p>出典の権利を要確認。</p>')
block = '<!--credits:start-->\n' + '\n'.join(h) + '\n        <!--credits:end-->'
p = os.path.join(root, 'index.html')
html = open(p, encoding='utf8').read()
new = re.sub(r'<!--credits:start-->.*?<!--credits:end-->', lambda _: block, html, flags=re.S)
if new != html:
    open(p, 'w', encoding='utf8').write(new)
print('credits', dict(counts))
