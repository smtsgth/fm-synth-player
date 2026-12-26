#!/usr/bin/env python3
"""songs/ の曲の出典を集めて、CREDITS.md と画面の「曲の出典」ダイアログの曲数を作り直す。

出典は各 MML の先頭コメント「(… より)」から判定する (midi_to_mml.mjs の --credit が書く)。
midi_to_mml.mjs の最後に自動で呼ばれる。手で実行するには: python3 tools/make_credits.py
"""
import collections, json, os, re, sys

root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
songs = os.path.join(root, 'songs')
index = json.load(open(os.path.join(songs, 'index.json'), encoding='utf8'))
# このアプリ用に作ったオリジナル曲 (tools/compose_acid_jazz.mjs が書く) は、外部の出典の集計に入れない
originals = [e for e in index if e['composer'] == 'オリジナル・テスト']
index = [e for e in index if e['composer'] != 'オリジナル・テスト']

# 出典名 → (見出し, 説明, リンク, 権利)
SOURCES = {
    'music21 コーパス': ('music21 コーパス', 'バッハの 4 声のコラール、弦楽四重奏曲、歌曲など',
        'https://github.com/cuthbertLab/music21',
        'music21 は「各曲は米国で著作権が切れているか、利用を許諾されたもの」としている。商用利用に制限のある符号化が含まれる場合があり、詳細は music21 の `corpus/license.txt` を参照'),
    'Mutopia Project': ('Mutopia Project', 'バッハのインヴェンション、シンフォニア (定位つき版を含む)、平均律クラヴィーア曲集、オルガン曲 (コラール前奏曲など)、ヘンデルのオルガン曲、名曲集、モーツァルト・ベートーヴェン・シューベルト・メンデルスゾーン・シューマン・ドビュッシーの管弦楽曲、室内楽曲、歌曲、ピアノ曲など',
        'https://www.mutopiaproject.org/',
        'パブリックドメイン (各曲の個別ライセンスは Mutopia の曲ページで確認できる)。パッヘルベルのカノンは CC BY 4.0 (https://creativecommons.org/licenses/by/4.0/)、楽譜入力 Michael Fischer v. Mollard、MML に変換。ほかに CC BY / CC BY-SA の曲があり、各 MML の冒頭 (曲名の行) に Mutopia の番号・ライセンス・楽譜入力者を書いた (アヴェ・ヴェルム・コルプス K. 618: CC BY 4.0, Klaus Rettinghaus。ホルン協奏曲 K. 447・K. 495、英雄交響曲: CC BY-SA 3.0, Jay Anderson。月光 第 1 楽章: CC BY-SA 2.5, Stewart Holmes。無言歌 Op. 19-6: CC BY 3.0, Ryan Prince。弦楽八重奏曲 Op. 20: CC BY-SA 4.0, Alexander Klein。子供のためのアルバム Op. 68: CC BY-SA 2.5 / 3.0, Philippe Hézaine。アラベスク 第 2 番: CC BY-SA 4.0, Knute Snortum)。テンポ・強弱・音色を調整して MML に変換し、CC BY-SA の曲は MML も同じライセンス'),
    'NIFC': ('フレデリック・ショパン研究所 (NIFC) の初版譜データ (Humdrum)', 'ショパンのワルツ (14 曲)、練習曲 Op. 10・Op. 25 (全 24 曲)',
        'https://github.com/pl-wnifc/humdrum-chopin-first-editions',
        'CC BY 4.0 (https://creativecommons.org/licenses/by/4.0/)。First Editions of Fryderyk Chopin\'s Music, Copyright 2017-2021 The Fryderyk Chopin Institute (https://nifc.pl), https://chopinscores.org 。楽譜データを演奏用に変換し、テンポ・装飾音・強弱を補った'),
    'DCMLab': ('Digital and Cognitive Musicology Lab (DCMLab, EPFL) の楽譜データ', 'ドビュッシーのピアノ曲、シューマンの子供の情景・リーダークライス、シューベルトの冬の旅、ベートーヴェンのピアノソナタの一部',
        'https://github.com/DCMLab',
        'CC BY-NC-SA 4.0 (https://creativecommons.org/licenses/by-nc-sa/4.0/)。非営利に限る。元データは debussy_*、schumann_kinderszenen、schumann_liederkreis、schubert_winterreise、beethoven_piano_sonatas の各リポジトリ。楽譜データを演奏用に変換し、一部のテンポを補った。変換した MML も同じライセンス'),
    'ASAP': ('ASAP dataset (Foscarin ほか, ISMIR 2020) の楽譜 MIDI', 'ベートーヴェンのピアノソナタ、シューベルトの即興曲・ソナタ、シューマンのクライスレリアーナなど',
        'https://github.com/fosfrancesco/asap-dataset',
        'CC BY-NC-SA 4.0 (https://creativecommons.org/licenses/by-nc-sa/4.0/)。非営利に限る。一部のテンポと強弱を調整した。変換した MML も同じライセンス'),
    'craigsapp': ('Craig Stuart Sapp のモーツァルト ピアノソナタ楽譜データ (Humdrum)', 'モーツァルトのピアノソナタ 8 曲 (全 24 楽章)',
        'https://github.com/craigsapp/mozart-piano-sonatas',
        'CC BY-NC-SA 4.0 (https://creativecommons.org/licenses/by-nc-sa/4.0/)。非営利に限る。楽譜データを演奏用に変換した。変換した MML も同じライセンス'),
    'onlinesequencer.net': ('onlinesequencer.net の MIDI', 'ボッケリーニのメヌエット、ワーグナーの婚礼の合唱 (全曲版)、ポーランド民謡のクラリネットポルカ (合奏版・クラリネット版)、オッフェンバックの天国と地獄 (序曲)',
        'https://onlinesequencer.net/4353438',
        '利用者がサイトから用意したファイル。再配布の可否は作者・サイトの利用条件を要確認'),
    'mu-tech.co.jp': ('mu-tech.co.jp の MIDI', 'オッフェンバックのホフマンの舟歌 (全曲版)',
        'http://www.mu-tech.co.jp/FirstSongWeb/midi/Les_Contes_d_Hoffmann_unpluged.mid',
        '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認'),
    'windy-vis.com': ('windy-vis.com の MIDI', 'メンデルスゾーンの春の歌、J. シュトラウス I のラデツキー行進曲、エルガーの愛の挨拶 (全曲版)、宮城道雄の春の海 (MIDI の表記「Copyright © 2010 by Windy softmedia service」)',
        'https://windy-vis.com/',
        '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認'),
    'midi.kaigakan.akazunoma.com': ('midi.kaigakan.akazunoma.com の MIDI', 'ロッシーニの序曲 2 曲、ワーグナーのワルキューレの騎行、ヴェルディの凱旋行進曲 (全曲版)',
        'http://midi.kaigakan.akazunoma.com/',
        '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認'),
    'scorebase.org': ('scorebase.org の MIDI', 'プッチーニの誰も寝てはならぬ・私のお父さん、ラヴェルの亡き王女のためのパヴァーヌ、ガストルディの気ままな人 (全曲版)',
        'https://scorebase.org/',
        '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認'),
    'midisfree.com': ('midisfree.com の MIDI', 'シベリウスのフィンランディア、ボロディンの韃靼人の踊り、熊蜂の飛行', 'https://midisfree.com/', '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認'),
    'kunstderfuge.com': ('kunstderfuge.com の MIDI', 'グリーグのペール・ギュント (朝・ソルヴェイグの歌)、ドヴォルザークのユーモレスク、チャイコフスキーの白鳥の湖・花のワルツ', 'https://kunstderfuge.com/', '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認 (個人利用に限る旨の条件がある場合があります)'),
    'ne.jp/asahi/yyy/simarisu': ('ne.jp/asahi/yyy/simarisu の MIDI', 'ヘンデルのオンブラ・マイ・フ', 'http://www.ne.jp/asahi/yyy/simarisu/midi/009/049.lzh', '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認'),
    'home.g07.itscom.net/chappy': ('home.g07.itscom.net/chappy の MIDI', 'ハイドンのセレナーデ', 'http://home.g07.itscom.net/chappy/', '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認'),
    'chiptune.app': ('chiptune.app の MIDI', 'ラヴェルのクープランの墓 (ピアノ組曲版、全 6 曲。作者表記「Oguri」。それをもとに本アプリで編成した管弦楽版 4 曲を含む)、ピアノ協奏曲 ト長調 (全 3 楽章。作者表記「J. Nishio」)', 'https://chiptune.app/browse/Classical%20MIDI/Ravel',
        '利用者がサイトから用意したファイル (https://chiptune.app/browse/Classical MIDI/Ravel)。再配布の可否はサイトの利用条件を要確認'),
    'gifx.co': ('gifx.co の MIDI', 'ポーランド民謡のクラリネットポルカ (バンド版)、メンデルスゾーンの無言歌集 Op. 38・53・62・67・85・102 のうち 33 曲 (データ作成: J. A. Gangi、G. Giulimondi、C. Mote、Angelo Ovidi。Ovidi の 6 曲は「Angelo Ovidi, 1999」の著作権表示あり)、ショパンの 3 つの新しい練習曲 第 2・3 番 (データ作成: Neil Martinez、Brian Bachelder。第 2 番は「(C) Neil Martinez」の著作権表示あり)、ショパンのワルツ第 15〜19 番 (第 15〜18 番は、アシュケナージの録音 (Decca) を採譜したとみられるデータ。拍を検出して小節に揃え、第 18 番は変ホ長調に移した。第 19 番のデータ作成は Antonio Laviano で「Copyright © 2003」の著作権表示あり)、モーツァルトのクラリネット協奏曲 K. 622 全 3 楽章 (データ作成: Reinier Bakels、1996 年)、メンデルスゾーンの「真夏の夜の夢」序曲 Op. 21 と劇音楽 Op. 61 のうち 12 曲 (データ作成: J. F. Lucarelli。「Copyright © 2001 by J.F. Lucarelli」の著作権表示あり)、メンデルスゾーンのヴァイオリン協奏曲 Op. 64 全 3 楽章 (データ作成: B. Fisher)、ピアノ協奏曲 第 1 番 Op. 25 全 3 楽章 (データ作成: M. G. Redding。強弱はこのプロジェクトで補った)',
        'https://gifx.co/',
        '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認'),
    'piano-midi.de': ('piano-midi.de の MIDI (データ作成: Bernd Krueger)', 'メンデルスゾーンの無言歌集 Op. 19-1〜4・Op. 30-1〜5',
        'http://www.piano-midi.de/',
        'Copyright © 2004–2015 by Bernd Krueger。利用者がサイトから用意したファイル。強弱を調整して MML に変換した。再配布の条件はサイトの利用条件を要確認'),
    'tirolmusic.blogspot.com': ("Tirol's midi works の MIDI (データ作成: Tirol)", 'シューマンのピアノ協奏曲 イ短調 Op. 54',
        'http://tirolmusic.blogspot.com/2010/05/schumann-piano-concerto-in-minor-op54.html',
        'Copyright (C) 2010 Tirol。CC BY-NC-SA 2.1 JP (表示・非営利・継承、http://creativecommons.org/licenses/by-nc-sa/2.1/jp/)。楽章ごとに分け、強弱とテンポの指定をまとめて MML に変換した。変換した MML にも同じ条件が適用される'),
    'papageno620.sakura.ne.jp': ('papageno620.sakura.ne.jp の MIDI (データ作成: 島田哲夫)', 'ドヴォルザークの交響曲第 9 番「新世界より」全 4 楽章',
        'https://papageno620.sakura.ne.jp/sub6/dvosym9/dvosym9_1.mid',
        '利用者がサイトから用意したファイル。再配布の可否はサイトの利用条件を要確認'),
    'Wikimedia Commons': ('Wikimedia Commons の MIDI (データ作成: Michael A. Abelson、D.L. Viens、改訂: wangyichi)', 'ベートーヴェンの交響曲第 9 番 全 4 楽章',
        'https://commons.wikimedia.org/wiki/File:Sym_9_Fourth_Movement.mid',
        '掲載ページの表示はパブリックドメイン (PD-old)。データ作成者の許諾の記載はないので要確認'),
    'IMSLP': ('IMSLP の MIDI (データ作成: Robert A. Hudson)', 'ピアポントのジングルベル (原題 The One Horse Open Sleigh)',
        'https://imslp.org/wiki/The_One_Horse_Open_Sleigh_(Pierpont%2C_James)',
        'CC BY 4.0 (https://creativecommons.org/licenses/by/4.0/)。MML に変換'),
    'WIMA': ('Werner Icking Music Archive (IMSLP) の MIDI (データ作成: Sven Dierke)', 'ピアポントのジングルベル (合唱とピアノ版)',
        'https://imslp.org/wiki/The_One_Horse_Open_Sleigh_(Pierpont%2C_James)',
        'CC BY-NC-SA 3.0 (https://creativecommons.org/licenses/by-nc-sa/3.0/)。非営利に限る。変換した MML も同じライセンス'),
    'midiworld.com': ('midiworld.com の MIDI', 'バッハの小フーガ ト短調 BWV 578',
        'https://www.midiworld.com/',
        '利用者がサイトから用意したファイル (https://www.midiworld.com/download/4935)。再配布の可否はサイトの利用条件を要確認'),
}

# 作曲者の正式名称 (曲選択画面の作曲者名 → 日本語の正式名, 原語, 生没年)
COMPOSERS = {
    'ガストルディ': ('ジョヴァンニ・ジャコモ・ガストルディ', 'Giovanni Giacomo Gastoldi', 'c.1554–1609'),
    'ボッケリーニ': ('ルイジ・ボッケリーニ', 'Luigi Boccherini', '1743–1805'),
    'オッフェンバック': ('ジャック・オッフェンバック', 'Jacques Offenbach', '1819–1880'),
    'バッハ': ('ヨハン・ゼバスティアン・バッハ', 'Johann Sebastian Bach', '1685–1750'),
    'ヴィヴァルディ': ('アントニオ・ヴィヴァルディ', 'Antonio Vivaldi', '1678–1741'),
    'ヘンデル': ('ゲオルク・フリードリヒ・ヘンデル', 'George Frideric Handel', '1685–1759'),
    'ハイドン': ('フランツ・ヨーゼフ・ハイドン', 'Franz Joseph Haydn', '1732–1809'),
    'モーツァルト': ('ヴォルフガング・アマデウス・モーツァルト', 'Wolfgang Amadeus Mozart', '1756–1791'),
    'ベートーヴェン': ('ルートヴィヒ・ヴァン・ベートーヴェン', 'Ludwig van Beethoven', '1770–1827'),
    'ウェーバー': ('カール・マリア・フォン・ウェーバー', 'Carl Maria von Weber', '1786–1826'),
    'シューベルト': ('フランツ・シューベルト', 'Franz Schubert', '1797–1828'),
    'メンデルスゾーン': ('フェリックス・メンデルスゾーン', 'Felix Mendelssohn Bartholdy', '1809–1847'),
    'サン=サーンス': ('カミーユ・サン=サーンス', 'Camille Saint-Saëns', '1835–1921'),
    'ビゼー': ('ジョルジュ・ビゼー', 'Georges Bizet', '1838–1875'),
    'グリーグ': ('エドヴァルド・グリーグ', 'Edvard Grieg', '1843–1907'),
    'ドヴォルザーク': ('アントニーン・ドヴォルザーク', 'Antonín Dvořák', '1841–1904'),
    'チャイコフスキー': ('ピョートル・チャイコフスキー', 'Pyotr Tchaikovsky', '1840–1893'),
    'リスト': ('フランツ・リスト', 'Franz Liszt', '1811–1886'),
    'ショパン': ('フレデリック・ショパン', 'Frédéric Chopin', '1810–1849'),
    'シューマン': ('ローベルト・シューマン', 'Robert Schumann', '1810–1856'),
    'ヴェルディ': ('ジュゼッペ・ヴェルディ', 'Giuseppe Verdi', '1813–1901'),
    'クララ・シューマン': ('クララ・シューマン (旧姓ヴィーク)', 'Clara Schumann, née Wieck', '1819–1896'),
    'J. シュトラウス II': ('ヨハン・シュトラウス 2 世', 'Johann Strauss II', '1825–1899'),
    'ブラームス': ('ヨハネス・ブラームス', 'Johannes Brahms', '1833–1897'),
    'ムソルグスキー': ('モデスト・ムソルグスキー', 'Modest Mussorgsky', '1839–1881'),
    'シベリウス': ('ジャン・シベリウス', 'Jean Sibelius', '1865–1957'),
    'スメタナ': ('ベドルジハ・スメタナ', 'Bedřich Smetana', '1824–1884'),
    'ボロディン': ('アレクサンドル・ボロディン', 'Alexander Borodin', '1833–1887'),
    'リムスキー=コルサコフ': ('ニコライ・リムスキー=コルサコフ', 'Nikolai Rimsky-Korsakov', '1844–1908'),
    'ラヴェル': ('モーリス・ラヴェル', 'Maurice Ravel', '1875–1937'),
    'ドビュッシー': ('クロード・ドビュッシー', 'Claude Debussy', '1862–1918'),
    'サティ': ('エリック・サティ', 'Erik Satie', '1866–1925'),
    'ジョプリン': ('スコット・ジョプリン', 'Scott Joplin', '1868–1917'),
    '宮城道雄': ('宮城道雄', 'Miyagi Michio', '1894–1956'),
    'パッヘルベル': ('ヨハン・パッヘルベル', 'Johann Pachelbel', '1653–1706'),
    'ペツォールト': ('クリスティアン・ペツォールト', 'Christian Petzold', '1677–1733'),
    'ピアポント': ('ジェームズ・ピアポント', 'James Pierpont', '1822–1893'),
    '民謡・賛美歌': ('民謡・賛美歌 (作者不詳)', '', '—'),
}
def formal(c):
    j, o, y = COMPOSERS.get(c, (c, '', ''))
    return f'{j} ({o}, {y})' if o else j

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
comp_counts = collections.Counter()
group_comp = {}
counts = collections.Counter()
for e in index:
    s = source_of(e)
    counts[s] += 1
    groups[(s, e['group'])].append(e)
    comp_counts[e['composer']] += 1
    group_comp[e['group']] = e['composer']

o = ['# 外部から取り込んだ曲の出典\n',
     f'`songs/` の外部から取り込んだ曲 (全 {len(index)} 曲) の出典と権利についての一覧です。'
     'このファイルは `tools/make_credits.py` が作ります (手で直さないでください)。\n',
     '## 出典\n', '| 出典 | 曲数 | 内容 | ライセンス・権利 |', '|---|---|---|---|']
for k, (title, desc, url, rights) in SOURCES.items():
    o.append(f'| {("[" + title + "](" + url + ")") if url else title} | {counts[k]} | {desc} | {rights} |')
for k in counts:
    if k not in SOURCES:
        o.append(f'| {k} | {counts[k]} | | (要確認) |')
o += [f'| 本アプリのオリジナル曲 (songs/) | {len(originals)} | `songs/aj-*.mml` の acid jazz (`tools/compose_acid_jazz.mjs` で作曲) | このプロジェクトで作ったオリジナル曲 |',
      '| 本アプリ内蔵曲 | | `src/Songs/` の内蔵曲 | このプロジェクトで作ったオリジナル曲と、音色の確認用の曲 (全 128 音色めぐりなど) |\n',
      '## 作曲者\n', '原語名と生没年は米国議会図書館 (Library of Congress) の典拠データ (id.loc.gov) と照合済み (ハイドンは同データでは Joseph Haydn、本表は通称の Franz Joseph Haydn。宮城道雄は日本語版ウィキペディア、パッヘルベルは Mutopia Project の表記、ペツォールトは VIAF、ピアポントは IMSLP で確認)。生没年は Mutopia Project の作曲者表記とも一致する。日本語表記は本プロジェクトでの表記。\n', '| 作曲者 | 正式名称 | 生没年 | 曲数 |', '|---|---|---|---|']
def by_year(c):
    return COMPOSERS.get(c, ('', '', '9999'))[2]
for c, n in sorted(comp_counts.items(), key=lambda kv: by_year(kv[0])):
    j, orig, y = COMPOSERS.get(c, (c, '', ''))
    o.append(f'| {c} | {j}' + (f' ({orig})' if orig else '') + f' | {y} | {n} |')
o += ['', '## 曲ごとの一覧\n']
for (s, g), es in sorted(groups.items()):
    o.append(f'### {g} — {formal(group_comp[g])} / {s} ({len(es)} 曲)\n')
    o.append('| 曲名 | ファイル |\n|---|---|')
    o += [f"| {e['name']} | `songs/{e['file']}` |" for e in es]
    o.append('')
for g in dict.fromkeys(e['group'] for e in originals):
    es = [e for e in originals if e['group'] == g]
    o.append(f'### {g} — 本アプリのオリジナル曲 ({len(es)} 曲)\n')
    o.append('| 曲名 | ファイル |\n|---|---|')
    o += [f"| {e['name']} | `songs/{e['file']}` |" for e in es]
    o.append('')
open(os.path.join(root, 'CREDITS.md'), 'w', encoding='utf8').write('\n'.join(o))

# 画面のダイアログ (index.html の目印の間)
h = []
for k, (title, desc, url, rights) in SOURCES.items():
    if counts[k]:
        h.append(f'        <h3>{title} ({counts[k]} 曲)</h3>\n'
                 f'        <p>{desc}。{('<a href="' + url + '" target="_blank" rel="noopener">' + title + '</a>') if url else title} の楽譜データから変換しました。{rights.replace("`", "")}。</p>')
for k in counts:
    if k not in SOURCES:
        h.append(f'        <h3>{k} ({counts[k]} 曲)</h3>\n        <p>出典の権利を要確認。</p>')
names = '、'.join(COMPOSERS.get(c, (c,))[0] for c in sorted(comp_counts, key=by_year))
h.append(f'        <h3>作曲者</h3>\n        <p>{names}。(正式名称・生没年は <a href="https://github.com/smtsgth/fm-synth-player/blob/main/CREDITS.md" target="_blank" rel="noopener">CREDITS.md</a>)</p>')
if originals:
    h.append(f'        <h3>本アプリのオリジナル曲 ({len(originals)} 曲)</h3>\n'
             '        <p>曲の一覧の「Acid Jazz」の曲は、このアプリ用に作ったオリジナル曲です (外部の曲の取り込みではありません)。</p>')
block = '<!--credits:start-->\n' + '\n'.join(h) + '\n        <!--credits:end-->'
p = os.path.join(root, 'index.html')
html = open(p, encoding='utf8').read()
new = re.sub(r'<!--credits:start-->.*?<!--credits:end-->', lambda _: block, html, flags=re.S)
if new != html:
    open(p, 'w', encoding='utf8').write(new)
print('credits', dict(counts), 'originals', len(originals))
