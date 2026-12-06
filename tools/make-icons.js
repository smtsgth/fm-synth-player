/*
 * make-icons.js — アイコンの画像ファイルを作る (開発用)
 *
 *   python3 -m http.server 8123   (リポジトリの直下で)
 *   node tools/make-icons.js
 *
 * 作るもの
 *   icons/favicon-32.png, icons/favicon-16.png, icons/apple-touch-icon.png (180px)  ← icons/favicon.svg から
 *   icons/instruments/<名前>.svg, <名前>.png (128px)                              ← js/icons.js の楽器アイコン
 * Playwright (Chromium) を使う。
 */
const fs = require('fs');
const path = require('path');
const { chromium } = require('playwright');

const ROOT = path.join(__dirname, '..');
const URL = process.env.ICON_URL || 'http://localhost:8123/index.html';
const SIZE = 128, PAD = 8;

(async () => {
  const browser = await chromium.launch();
  const page = await browser.newPage();
  await page.goto(URL);
  await page.waitForFunction(() => typeof FMIcons !== 'undefined');

  // 楽器アイコン: SVG (余白 8px) と PNG (透明な背景)
  const out = await page.evaluate(({ SIZE, PAD }) => {
    const res = {};
    for (const key of Object.keys(FMIcons.ICONS)) {
      const cv = document.createElement('canvas');
      cv.width = cv.height = SIZE;
      FMIcons.draw(cv.getContext('2d'), key, PAD, PAD, SIZE - PAD * 2);
      res[key] = { svg: FMIcons.svgFile(key, SIZE, PAD), png: cv.toDataURL('image/png').split(',')[1] };
    }
    return res;
  }, { SIZE, PAD });
  const dir = path.join(ROOT, 'icons', 'instruments');
  fs.mkdirSync(dir, { recursive: true });
  for (const [key, v] of Object.entries(out)) {
    fs.writeFileSync(path.join(dir, `${key}.svg`), v.svg);
    fs.writeFileSync(path.join(dir, `${key}.png`), Buffer.from(v.png, 'base64'));
  }

  // ファビコン: SVG を各サイズの PNG に
  const fav = fs.readFileSync(path.join(ROOT, 'icons', 'favicon.svg'), 'utf8');
  for (const [name, s] of [['favicon-16.png', 16], ['favicon-32.png', 32], ['apple-touch-icon.png', 180]]) {
    const b64 = await page.evaluate(async ({ fav, s, name }) => {
      const img = new Image();
      img.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(fav);
      await img.decode();
      const cv = document.createElement('canvas');
      cv.width = cv.height = s;
      const c = cv.getContext('2d');
      if (name.startsWith('apple')) { c.fillStyle = '#0d9488'; c.fillRect(0, 0, s, s); } // iOS は角を自分で丸める
      c.drawImage(img, 0, 0, s, s);
      return cv.toDataURL('image/png').split(',')[1];
    }, { fav, s, name });
    fs.writeFileSync(path.join(ROOT, 'icons', name), Buffer.from(b64, 'base64'));
  }
  console.log(`instruments: ${Object.keys(out).length}, favicons: 3`);
  await browser.close();
})();
