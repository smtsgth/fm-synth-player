/*
 * icons.js — 楽器のアイコン
 *
 * 音色の系統 (8 音色ずつ、PATCH_FAMILIES と同じ並び) ごとのアイコンと、ドラム用のアイコン。
 * 24×24 の SVG パス (s: 線で描く部分、f: 塗りつぶす部分) で定義し、DOM では <svg>、canvas では Path2D で描く。
 *
 * FMIcons.keyOf(patch)                       → アイコンの名前 (音色番号から。160 以上はドラム)
 * FMIcons.svg(patchOrKey, size)              → SVG 文字列 (色は currentColor)
 * FMIcons.draw(ctx, patchOrKey, x, y, size, color)
 */
const FMIcons = (() => {
  'use strict';

  const ICONS = {
    piano: { s: 'M3 6h18v12H3z M9 13v5 M15 13v5', f: 'M6.5 6h3v7h-3z M14.5 6h3v7h-3z' },
    mallet: { s: 'M3 10h4v9H3z M9.5 8h4v11h-4z M16 6h4v13h-4z M21 2l-6 6', f: 'M19.6 1.4a1.6 1.6 0 1 0 3.2 0a1.6 1.6 0 1 0-3.2 0' },
    organ: { s: 'M3 21h18 M5 21V11a1 1 0 0 1 2 0v10 M9 21V7a1 1 0 0 1 2 0v14 M13 21V5a1 1 0 0 1 2 0v16 M17 21V9a1 1 0 0 1 2 0v12' },
    guitar: { s: 'M3.5 15.5a5 5 0 1 0 10 0a5 5 0 1 0-10 0 M11.5 12.5L19 5 M17.5 3.5l3 3 M6 18l5-5', f: 'M7.3 15.5a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0-2.4 0' },
    bass: { s: 'M3 17.5a4 4 0 1 0 8 0a4 4 0 1 0-8 0 M9 15L21 3 M10.5 16.5L22.5 4.5 M5 19.5l4-4', f: 'M20 1.5l3 3-1 1-3-3z' },
    violin: { s: 'M12 2v5 M12 7c-3 0-4 2-2.5 4-2.5 1.5-2.5 6.5 2.5 7.5 5-1 5-6 2.5-7.5 1.5-2 .5-4-2.5-4z M10.5 14h3 M3 21L21 5' },
    ensemble: { s: 'M5 8.5a3 3 0 1 0 6 0a3 3 0 1 0-6 0 M13 8.5a3 3 0 1 0 6 0a3 3 0 1 0-6 0 M2.5 20c0-4 2.5-6 5.5-6s5.5 2 5.5 6 M10.5 20c0-4 2.5-6 5.5-6s5.5 2 5.5 6' },
    brass: { s: 'M2 12h12 M14 10l7-5v14l-7-5z M5.5 12V8 M8.5 12V8 M11.5 12V8 M4 8h9' },
    reed: { s: 'M6 3h5 M9 3v11a5 5 0 0 0 10 0V9 M16.5 9h5', f: 'M8 6.5h2v2H8z M8 10.5h2v2H8z' },
    pipe: { s: 'M2.5 19.5l2 2L19.5 6.5l-2-2z M17.5 4.5l2.5-2.5 2 2-2.5 2.5', f: 'M7.9 15.1a1 1 0 1 0 2 0a1 1 0 1 0-2 0 M10.9 12.1a1 1 0 1 0 2 0a1 1 0 1 0-2 0 M13.9 9.1a1 1 0 1 0 2 0a1 1 0 1 0-2 0' },
    lead: { s: 'M2 17L8 7v10l6-10v10l6-10v10' },
    pad: { s: 'M2 11c2.5-5 5-5 7.5 0s5 5 7.5 0 3.5-3 5-3 M2 16c2.5-3.5 5-3.5 7.5 0s5 3.5 7.5 0 3.5-2 5-2' },
    sparkle: { s: 'M12 3v5 M12 16v5 M3 12h5 M16 12h5 M6 6l2.8 2.8 M15.2 15.2L18 18 M18 6l-2.8 2.8 M8.8 15.2L6 18', f: 'M10.5 12a1.5 1.5 0 1 0 3 0a1.5 1.5 0 1 0-3 0' },
    ethnic: { s: 'M12 2v12 M10 3.5h4 M10 6h4 M7.5 14h9v7h-9z M12 14v7' },
    drum: { s: 'M4 9a8 3 0 1 0 16 0a8 3 0 1 0-16 0 M4 9v7a8 3 0 0 0 16 0V9 M8 2.5l3.5 5 M16 2.5l-3.5 5 M8 12v6 M16 12v6' },
    sfx: { s: 'M3 9h4l5-4v14l-5-4H3z M15.5 8.5a4.5 4.5 0 0 1 0 7 M18.5 5.5a8.5 8.5 0 0 1 0 13' },
    bell: { s: 'M12 3c-4 0-6 3-6 7v4l-2 3h16l-2-3v-4c0-4-2-7-6-7z M10 20a2 2 0 0 0 4 0 M12 1v2' },
    square: { s: 'M2 16h4V8h6v8h6V8h4' },
    chip: { s: 'M6.5 7.5h11a4.5 4.5 0 0 1 4.5 4.5v1.5a4 4 0 0 1-7.2 2.4H9.2A4 4 0 0 1 2 13.5V12a4.5 4.5 0 0 1 4.5-4.5z M7.5 10v5 M5 12.5h5', f: 'M15 11.5a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0-2.4 0 M17.6 14a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0-2.4 0' },
    cloud: { s: 'M7 18.5h10.5a4 4 0 0 0 .5-8 6 6 0 0 0-11.6-1.2A4.6 4.6 0 0 0 7 18.5z' },
    kit: { s: 'M2.5 14a6 2.4 0 1 0 12 0a6 2.4 0 1 0-12 0 M2.5 14v4.5a6 2.4 0 0 0 12 0V14 M14 5h8 M18 5v16 M4.5 3.5L8 11 M12.5 3.5L9 11' },
  };
  // 音色の系統 (PATCH_FAMILIES の順) → アイコン
  const FAMILY = ['piano', 'mallet', 'organ', 'guitar', 'bass', 'violin', 'ensemble', 'brass', 'reed', 'pipe',
    'lead', 'pad', 'sparkle', 'ethnic', 'drum', 'sfx', 'bell', 'square', 'chip', 'cloud'];

  const keyOf = (patch) => {
    if (typeof patch === 'string') return ICONS[patch] ? patch : 'piano';
    if (patch >= 160) return 'kit';
    return FAMILY[Math.floor(patch / 8)] || 'piano';
  };

  // 絵の実際の範囲 (線の太さ込み) を測り、枠いっぱいに合わせる正方形の範囲を求める
  const SW = 1.8; // 線の太さ (24 の枠で描いたとき)
  const boxes = new Map();
  let probe = null;
  function boxOf(key) {
    if (boxes.has(key)) return boxes.get(key);
    let bb = { x: 0, y: 0, width: 24, height: 24 };
    try {
      if (!probe) {
        probe = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
        probe.setAttribute('style', 'position:absolute;left:-9999px;top:0;width:24px;height:24px;visibility:hidden');
        probe.innerHTML = '<path/><path/>';
        document.body.appendChild(probe);
      }
      const ic = ICONS[key];
      const [ps, pf] = probe.children;
      ps.setAttribute('d', ic.s);
      pf.setAttribute('d', ic.f || 'M12 12h0');
      const a = ps.getBBox(), b = ic.f ? pf.getBBox() : a;
      const x0 = Math.min(a.x, b.x), y0 = Math.min(a.y, b.y);
      const x1 = Math.max(a.x + a.width, b.x + b.width), y1 = Math.max(a.y + a.height, b.y + b.height);
      if (x1 > x0 && y1 > y0) bb = { x: x0, y: y0, width: x1 - x0, height: y1 - y0 };
    } catch (e) { /* 測れないときは 24×24 のまま */ }
    const size = Math.max(bb.width, bb.height) + SW + 0.4;
    const box = { x: bb.x + bb.width / 2 - size / 2, y: bb.y + bb.height / 2 - size / 2, size };
    boxes.set(key, box);
    return box;
  }

  // 線の太さは表示の大きさに対して一定 (枠いっぱいに拡大しても太くなりすぎない)
  function svg(patch, size = 18) {
    const key = keyOf(patch);
    const ic = ICONS[key];
    const bx = boxOf(key);
    const sw = (SW * bx.size / 24).toFixed(2);
    return `<svg class="ficon" viewBox="${bx.x.toFixed(2)} ${bx.y.toFixed(2)} ${bx.size.toFixed(2)} ${bx.size.toFixed(2)}" width="${size}" height="${size}" aria-hidden="true">` +
      `<path d="${ic.s}" fill="none" stroke="currentColor" stroke-width="${sw}" stroke-linecap="round" stroke-linejoin="round"/>` +
      (ic.f ? `<path d="${ic.f}" fill="currentColor"/>` : '') + '</svg>';
  }

  const cache = new Map();
  function paths(key) {
    if (!cache.has(key)) {
      const ic = ICONS[key];
      cache.set(key, { s: new Path2D(ic.s), f: ic.f ? new Path2D(ic.f) : null });
    }
    return cache.get(key);
  }
  function draw(ctx, patch, x, y, size, color) {
    const key = keyOf(patch);
    const p = paths(key);
    const bx = boxOf(key);
    const k = size / bx.size;
    ctx.save();
    ctx.translate(x, y);
    ctx.scale(k, k);
    ctx.translate(-bx.x, -bx.y);
    ctx.strokeStyle = color;
    ctx.fillStyle = color;
    ctx.lineWidth = SW * bx.size / 24;
    ctx.lineCap = 'round';
    ctx.lineJoin = 'round';
    ctx.stroke(p.s);
    if (p.f) ctx.fill(p.f);
    ctx.restore();
  }

  return { keyOf, svg, draw, boxOf, ICONS, FAMILY };
})();
