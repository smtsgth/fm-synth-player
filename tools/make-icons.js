/*
 * make-icons.js — アイコンの画像ファイルを作る (開発用)
 *
 *   python3 -m http.server 8123   (リポジトリの直下で)
 *   node tools/make-icons.js
 *
 * 作るもの
 *   icons/favicon-32.png, icons/favicon-16.png, icons/apple-touch-icon.png (180px)  ← icons/favicon.svg から
 *   icons/instruments/<名前>.svg, <名前>.png (128px)                              ← src/Icons.json の楽器アイコン
 * Playwright (Chromium) を使う。
 *
 * 仕組み
 *   アイコンの絵は src/Icons.json に SVG のパスとして持っていて、描くのはアプリ (src/Icons.purs) なので、画面でしか描けない。
 *   そこでアプリを Chromium で開き、アプリが window.FMIcons に公開した関数 (src/Icons.js の exposeIconsImpl) を
 *   呼んで絵を取り出し、ファイルに書く。アプリを先に起動しておく必要があるのはこのため。
 *   ファビコンは、元になる icons/favicon.svg を各サイズの PNG に縮小して作る。
 *
 * 注意: 作ったファイルは icons/ に上書きされる。絵を直したら Icons.json を直して `npm run build` し、
 *       もう一度この手順で作り直す (手で icons/instruments/ を直しても、次の実行で消える)。
 */
const fs = require('fs');
const path = require('path');
const { chromium } = require('playwright');

// リポジトリの直下 (このファイルは tools/ にある)
const ROOT = path.join(__dirname, '..');
// アプリを配信している URL。環境変数 ICON_URL で変えられる (既定は python3 -m http.server 8123 の場所)
const URL = process.env.ICON_URL || 'http://localhost:8123/index.html';
// 楽器アイコンの一辺 (px) と、絵の周りの余白 (px)
const SIZE = 128, PAD = 8;

(async () => {
  // 画面なしの Chromium を起動し、アプリのページを開く
  const browser = await chromium.launch();
  const page = await browser.newPage();
  await page.goto(URL);
  // アプリの初期化が終わって、FMIcons が公開されるまで待つ
  await page.waitForFunction(() => typeof FMIcons !== 'undefined');

  // 楽器アイコン: SVG (余白 8px) と PNG (透明な背景)。
  // ページの中で実行する: 名前ごとにキャンバスへ描いて PNG (base64) にし、SVG は文字列で受け取って、まとめて返す
  const out = await page.evaluate(({ SIZE, PAD }) => {
    const res = {};
    for (const key of FMIcons.names) {
      const cv = document.createElement('canvas');
      cv.width = cv.height = SIZE;
      FMIcons.draw(cv.getContext('2d'), key, PAD, PAD, SIZE - PAD * 2);
      res[key] = { svg: FMIcons.svgFile(key, SIZE, PAD), png: cv.toDataURL('image/png').split(',')[1] };
    }
    return res;
  }, { SIZE, PAD });
  // 受け取ったものをファイルに書く (SVG はそのまま、PNG は base64 を元に戻して)
  const dir = path.join(ROOT, 'icons', 'instruments');
  fs.mkdirSync(dir, { recursive: true });
  for (const [key, v] of Object.entries(out)) {
    fs.writeFileSync(path.join(dir, `${key}.svg`), v.svg);
    fs.writeFileSync(path.join(dir, `${key}.png`), Buffer.from(v.png, 'base64'));
  }

  // ファビコン: SVG を各サイズの PNG に (16・32px はブラウザのタブ用、180px は iOS のホーム画面用)
  const fav = fs.readFileSync(path.join(ROOT, 'icons', 'favicon.svg'), 'utf8');
  for (const [name, s] of [['favicon-16.png', 16], ['favicon-32.png', 32], ['apple-touch-icon.png', 180]]) {
    const b64 = await page.evaluate(async ({ fav, s, name }) => {
      // SVG を画像として読み込み、キャンバスに縮小して描く
      const img = new Image();
      img.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(fav);
      await img.decode();
      const cv = document.createElement('canvas');
      cv.width = cv.height = s;
      const c = cv.getContext('2d');
      if (name.startsWith('apple')) { c.fillStyle = '#0d9488'; c.fillRect(0, 0, s, s); } // iOS は角を自分で丸める
      c.drawImage(img, 0, 0, s, s);
      // PNG にして base64 の部分だけ返す ("data:image/png;base64," を除く)
      return cv.toDataURL('image/png').split(',')[1];
    }, { fav, s, name });
    fs.writeFileSync(path.join(ROOT, 'icons', name), Buffer.from(b64, 'base64'));
  }
  // 作った数を表示して、ブラウザを閉じる
  console.log(`instruments: ${Object.keys(out).length}, favicons: 3`);
  await browser.close();
})();
