"""music21 のコーパス (パブリックドメインの楽譜データ) から曲を選び、MIDI にして書き出す。

使い方: python3 tools/corpus_to_midi.py <出力ディレクトリ>
  出力ディレクトリに <id>.mid と manifest.json (id, group, name) を作る。
  この MIDI を tools/midi_to_mml.mjs で MML にして songs/ に置く。
"""
import json, os, re, sys, glob
from music21 import converter, instrument, stream, corpus as c21

out = sys.argv[1]
os.makedirs(out, exist_ok=True)
root = os.path.join(os.path.dirname(c21.__file__))


def f(*parts):
    return os.path.join(root, *parts)


jobs = []  # (id, group, name, path, mode)

# バッハ: 4 声のコラール (BWV 250〜438) と平均律の前奏曲
for p in sorted(glob.glob(f('bach', 'bwv[2-4][0-9][0-9].mxl'))):
    n = int(re.search(r'bwv(\d+)', p).group(1))
    if 250 <= n <= 438:
        jobs.append((f'bach-bwv{n}', 'バッハ 4 声のコラール', f'コラール BWV {n}', p, 'organ'))
jobs.append(('bach-bwv846', 'バッハ', '平均律クラヴィーア曲集 第 1 巻 第 1 番 前奏曲 BWV 846', f('bach', 'bwv846.mxl'), 'piano'))

# 弦楽四重奏曲 (ベートーヴェン・モーツァルト・ハイドン): 楽章ごと
def quartets(comp, group, label):
    for d in sorted(glob.glob(f(comp, '*', ''))):
        base = os.path.basename(os.path.dirname(d))
        for p in sorted(glob.glob(os.path.join(d, 'movement*.*'))):
            m = re.search(r'movement(\d+)', os.path.basename(p))
            jobs.append((f'{comp}-{base}-m{m.group(1)}', group, f'{label} {base} 第 {m.group(1)} 楽章', p, 'strings'))
    for p in sorted(glob.glob(f(comp, '*.mxl'))):
        base = os.path.splitext(os.path.basename(p))[0]
        jobs.append((f'{comp}-{base}', group, f'{label} {base}', p, 'strings'))

quartets('beethoven', 'ベートーヴェン 弦楽四重奏曲', '弦楽四重奏曲')
quartets('mozart', 'モーツァルト', '弦楽四重奏曲 / ソナタ')
quartets('haydn', 'ハイドン 弦楽四重奏曲', '弦楽四重奏曲')

# そのほかの曲 (全曲)
for id_, group, name, rel, mode in [
    ('handel-lascia', 'ヘンデル', 'ラスキア・チオ・ピアンガ (オペラ「リナルド」)', f('handel', 'Lascia_chio_pianga.mxl'), 'keep'),
    ('schubert-lindenbaum', 'シューベルト', '菩提樹 (冬の旅)', f('schubert', 'Lindenbaum.xml'), 'keep'),
    ('verdi-donna', 'ヴェルディ', '女心の歌 (リゴレット)', f('verdi', 'laDonnaEMobile.mxl'), 'keep'),
    ('joplin-maple', 'ジョプリン', 'メイプル・リーフ・ラグ', f('joplin', 'maple_leaf_rag.mxl'), 'piano'),
    ('chopin-mazurka06-2', 'ショパン', 'マズルカ 第 6 番 (作品 7-2)', f('chopin', 'mazurka06-2.krn'), 'piano'),
    ('weber-concertino', 'ウェーバー', 'クラリネット小協奏曲', f('weber', 'concertino_clarinet.mxl'), 'keep'),
    ('schumann-dichterliebe2', 'シューマン', '詩人の恋 第 2 曲', f('schumann_robert', 'dichterliebe_no2.xml'), 'keep'),
    ('schumann-op48no2', 'シューマン', '詩人の恋より 作品 48-2', f('schumann_robert', 'opus48no2.mxl'), 'keep'),
    ('clara-polonaise1', 'クララ・シューマン', 'ポロネーズ 第 1 番 作品 1', f('schumann_clara', 'polonaise_op1n1.mxl'), 'piano'),
    ('clara-polonaise2', 'クララ・シューマン', 'ポロネーズ 第 2 番 作品 1', f('schumann_clara', 'polonaise_op1n2.mxl'), 'piano'),
    ('clara-polonaise3', 'クララ・シューマン', 'ポロネーズ 第 3 番 作品 1', f('schumann_clara', 'polonaise_op1n3.mxl'), 'piano'),
    ('clara-polonaise4', 'クララ・シューマン', 'ポロネーズ 第 4 番 作品 1', f('schumann_clara', 'polonaise_op1n4.mxl'), 'piano'),
    ('corelli-grave', 'コレッリ', 'トリオソナタ 作品 3-1 グラーヴェ', f('corelli', '1grave.xml'), 'keep'),
]:
    if os.path.exists(rel):
        jobs.append((id_, group, name, rel, mode))

progs = {'organ': instrument.Organ, 'piano': instrument.Piano}
strings = [instrument.Violin, instrument.Violin, instrument.Viola, instrument.Violoncello]

manifest = []
for id_, group, name, path, mode in jobs:
    try:
        s = converter.parse(path)
        parts = list(s.parts) if hasattr(s, 'parts') and len(s.parts) else [s]
        if mode == 'organ':
            for p in parts:
                p.insert(0, instrument.Organ())
        elif mode == 'piano':
            for p in parts:
                p.insert(0, instrument.Piano())
        elif mode == 'strings':
            if len(parts) == 4:
                for p, I in zip(parts, strings):
                    p.insert(0, I())
        s.write('midi', fp=os.path.join(out, id_ + '.mid'))
        manifest.append({'id': id_, 'group': group, 'name': name})
        print('ok', id_, len(parts), flush=True)
    except Exception as e:
        print('NG', id_, type(e).__name__, str(e)[:100], flush=True)

with open(os.path.join(out, 'manifest.json'), 'w', encoding='utf-8') as fp:
    json.dump(manifest, fp, ensure_ascii=False, indent=0)
print('total', len(manifest))
