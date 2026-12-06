/*
 * icons.js — 楽器のアイコン (色付き)
 *
 * 音色の系統 (8 音色ずつ、PATCH_FAMILIES と同じ並び) ごとのアイコンと、ドラム用のアイコン。
 * 24×24 の枠に、重ねて描く層 (塗り fill・線 stroke・線の太さの倍率 w) で定義する。
 * 表示するときは絵の実際の範囲を測り、枠いっぱいに合わせる。
 *
 * FMIcons.keyOf(patch)                  → アイコンの名前 (音色番号から。160 以上はドラム)
 * FMIcons.svg(patchOrKey, size)         → DOM に入れる SVG 文字列
 * FMIcons.svgFile(key, size, pad)       → 単独の SVG ファイルの中身 (余白 pad px)
 * FMIcons.draw(ctx, patchOrKey, x, y, size)
 */
const FMIcons = (() => {
  'use strict';

  // [d, fill, stroke, w]  (fill / stroke が null ならその描き方はしない。w は線の太さの倍率)
  const ICONS = {
    piano: [
      ['M3 6h18v12H3z', '#fffdf5', '#3b3030'],
      ['M3 6h18v2.2H3z', '#dc2626', null],
      ['M9 13v5 M15 13v5', null, '#3b3030'],
      ['M6.5 8.2h3V13h-3z M14.5 8.2h3V13h-3z', '#1f2933', null],
      ['M3 6h18v12H3z', null, '#3b3030'],
    ],
    mallet: [
      ['M3 10h4v9H3z', '#ef4444', '#374151'],
      ['M9.5 8h4v11h-4z', '#f59e0b', '#374151'],
      ['M16 6h4v13h-4z', '#10b981', '#374151'],
      ['M21 2l-6 6', null, '#92400e'],
      ['M19.6 1.4a1.6 1.6 0 1 0 3.2 0a1.6 1.6 0 1 0-3.2 0', '#dc2626', null],
    ],
    organ: [
      ['M5 21V11a1 1 0 0 1 2 0v10z', '#fcd34d', '#92400e'],
      ['M9 21V7a1 1 0 0 1 2 0v14z', '#fbbf24', '#92400e'],
      ['M13 21V5a1 1 0 0 1 2 0v16z', '#fcd34d', '#92400e'],
      ['M17 21V9a1 1 0 0 1 2 0v12z', '#fbbf24', '#92400e'],
      ['M3 21h18', null, '#92400e'],
    ],
    guitar: [
      ['M11.5 12.5L19 5', null, '#7c2d12', 1.6],
      ['M17.5 3.5l3 3', null, '#7c2d12', 1.4],
      ['M3.5 15.5a5 5 0 1 0 10 0a5 5 0 1 0-10 0', '#f59e0b', '#7c2d12'],
      ['M7.3 15.5a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0-2.4 0', '#451a03', null],
      ['M6 18l5-5', null, '#fde68a', 0.6],
    ],
    bass: [
      ['M9 15L21 3 M10.5 16.5L22.5 4.5', null, '#78350f'],
      ['M3 17.5a4 4 0 1 0 8 0a4 4 0 1 0-8 0', '#ef4444', '#450a0a'],
      ['M5 19.5l4-4', null, '#fecaca', 0.7],
      ['M20 1.5l3 3-1 1-3-3z', '#450a0a', '#450a0a', 0.6],
    ],
    violin: [
      ['M12 2v5', null, '#431407', 1.3],
      ['M12 7c-3 0-4 2-2.5 4-2.5 1.5-2.5 6.5 2.5 7.5 5-1 5-6 2.5-7.5 1.5-2 .5-4-2.5-4z', '#c2410c', '#431407'],
      ['M10.5 14h3', null, '#fed7aa', 0.8],
      ['M3 21L21 5', null, '#a16207', 0.9],
    ],
    ensemble: [
      ['M10.5 20c0-4 2.5-6 5.5-6s5.5 2 5.5 6z', '#f9a8d4', '#831843'],
      ['M13 8.5a3 3 0 1 0 6 0a3 3 0 1 0-6 0', '#fbcfe8', '#831843'],
      ['M2.5 20c0-4 2.5-6 5.5-6s5.5 2 5.5 6z', '#93c5fd', '#1e3a8a'],
      ['M5 8.5a3 3 0 1 0 6 0a3 3 0 1 0-6 0', '#dbeafe', '#1e3a8a'],
    ],
    brass: [
      ['M2 12h12 M4 8h9', null, '#92400e', 1.6],
      ['M2 12h12 M4 8h9', null, '#fcd34d', 0.7],
      ['M5.5 12V8 M8.5 12V8 M11.5 12V8', null, '#92400e'],
      ['M14 10l7-5v14l-7-5z', '#fbbf24', '#92400e'],
    ],
    reed: [
      ['M9 3v11a5 5 0 0 0 10 0V9', null, '#78350f', 2.2],
      ['M9 3v11a5 5 0 0 0 10 0V9', null, '#f2c14e', 1.2],
      ['M6 3h5', null, '#1f2933'],
      ['M16.5 9h5', null, '#78350f'],
      ['M7.8 6.3h2.4v2.2H7.8z M7.8 10.3h2.4v2.2H7.8z', '#78350f', null],
    ],
    pipe: [
      ['M2.5 19.5l2 2L19.5 6.5l-2-2z', '#e2e8f0', '#334155'],
      ['M17.5 4.5l2.5-2.5 2 2-2.5 2.5z', '#94a3b8', '#334155'],
      ['M7.9 15.1a1 1 0 1 0 2 0a1 1 0 1 0-2 0 M10.9 12.1a1 1 0 1 0 2 0a1 1 0 1 0-2 0 M13.9 9.1a1 1 0 1 0 2 0a1 1 0 1 0-2 0', '#334155', null],
    ],
    lead: [
      ['M2 17L8 7v10z M8 17l6-10v10z M14 17l6-10v10z', '#ddd6fe', null],
      ['M2 17L8 7v10l6-10v10l6-10v10', null, '#7c3aed', 1.2],
    ],
    pad: [
      ['M2 11c2.5-5 5-5 7.5 0s5 5 7.5 0 3.5-3 5-3', null, '#0ea5e9', 1.3],
      ['M2 16c2.5-3.5 5-3.5 7.5 0s5 3.5 7.5 0 3.5-2 5-2', null, '#a78bfa', 1.3],
    ],
    sparkle: [
      ['M6 6l2.8 2.8 M15.2 15.2L18 18 M18 6l-2.8 2.8 M8.8 15.2L6 18', null, '#ec4899'],
      ['M12 3v5 M12 16v5 M3 12h5 M16 12h5', null, '#f59e0b', 1.2],
      ['M10 12a2 2 0 1 0 4 0a2 2 0 1 0-4 0', '#facc15', '#f97316', 0.7],
    ],
    ethnic: [
      ['M12 2v12', null, '#78350f', 1.4],
      ['M10 3.5h4 M10 6h4', null, '#1f2933'],
      ['M7.5 14h9v7h-9z', '#fde68a', '#78350f'],
      ['M12 14v7', null, '#78350f', 0.7],
    ],
    drum: [
      ['M8 2.5l3.5 5 M16 2.5l-3.5 5', null, '#92400e'],
      ['M4 9v7a8 3 0 0 0 16 0V9a8 3 0 0 1-16 0z', '#ef4444', '#7f1d1d'],
      ['M8 12v6 M16 12v6', null, '#fecaca', 0.8],
      ['M4 9a8 3 0 1 0 16 0a8 3 0 1 0-16 0', '#fef3c7', '#7f1d1d'],
    ],
    sfx: [
      ['M3 9h4l5-4v14l-5-4H3z', '#64748b', '#1e293b'],
      ['M15.5 8.5a4.5 4.5 0 0 1 0 7', null, '#22c55e', 1.2],
      ['M18.5 5.5a8.5 8.5 0 0 1 0 13', null, '#3b82f6', 1.2],
    ],
    bell: [
      ['M12 1v2', null, '#92400e'],
      ['M10 20a2 2 0 0 0 4 0z', '#b45309', '#92400e'],
      ['M12 3c-4 0-6 3-6 7v4l-2 3h16l-2-3v-4c0-4-2-7-6-7z', '#fbbf24', '#92400e'],
      ['M9 6.5c-.8 1-1.2 2.2-1.2 3.5', null, '#fef3c7', 0.8],
    ],
    square: [
      ['M6 16V8h6v8z M18 16V8h4v8z', '#d1fae5', null],
      ['M2 16h4V8h6v8h6V8h4', null, '#059669', 1.2],
    ],
    chip: [
      ['M6.5 7.5h11a4.5 4.5 0 0 1 4.5 4.5v1.5a4 4 0 0 1-7.2 2.4H9.2A4 4 0 0 1 2 13.5V12a4.5 4.5 0 0 1 4.5-4.5z', '#a78bfa', '#3b0764'],
      ['M7.5 10v5 M5 12.5h5', null, '#1f2933', 1.2],
      ['M15 11.5a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0-2.4 0', '#ef4444', null],
      ['M17.6 14a1.2 1.2 0 1 0 2.4 0a1.2 1.2 0 1 0-2.4 0', '#facc15', null],
    ],
    cloud: [
      ['M7 18.5h10.5a4 4 0 0 0 .5-8 6 6 0 0 0-11.6-1.2A4.6 4.6 0 0 0 7 18.5z', '#e0f2fe', '#0369a1'],
      ['M9 15.5h7', null, '#7dd3fc', 0.9],
    ],
    kit: [
      ['M18 5v16', null, '#475569'],
      ['M14 5h8', null, '#ca8a04', 1.5],
      ['M2.5 14v4.5a6 2.4 0 0 0 12 0V14a6 2.4 0 0 1-12 0z', '#3b82f6', '#1e3a8a'],
      ['M2.5 14a6 2.4 0 1 0 12 0a6 2.4 0 1 0-12 0', '#eff6ff', '#1e3a8a'],
      ['M4.5 3.5L8 11 M12.5 3.5L9 11', null, '#92400e'],
    ],
  };
  // 音色の系統 (PATCH_FAMILIES の順) → アイコン
  const FAMILY = ['piano', 'mallet', 'organ', 'guitar', 'bass', 'violin', 'ensemble', 'brass', 'reed', 'pipe',
    'lead', 'pad', 'sparkle', 'ethnic', 'drum', 'sfx', 'bell', 'square', 'chip', 'cloud'];

  const keyOf = (patch) => {
    if (typeof patch === 'string') return ICONS[patch] ? patch : 'piano';
    if (patch >= 160) return 'kit';
    return FAMILY[Math.floor(patch / 8)] || 'piano';
  };

  const SW = 1.8; // 線の太さ (24 の枠で描いたとき)

  // 絵の実際の範囲 (線の太さ込み) を測り、枠いっぱいに合わせる正方形の範囲を求める
  const boxes = new Map();
  let probe = null;
  function boxOf(key) {
    if (boxes.has(key)) return boxes.get(key);
    let bb = { x: 0, y: 0, width: 24, height: 24 };
    try {
      if (!probe) {
        probe = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
        probe.setAttribute('style', 'position:absolute;left:-9999px;top:0;width:24px;height:24px;visibility:hidden');
        probe.innerHTML = '<path/>';
        document.body.appendChild(probe);
      }
      const pe = probe.firstChild;
      let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
      for (const [d, , stroke, w = 1] of ICONS[key]) {
        pe.setAttribute('d', d);
        const b = pe.getBBox();
        const half = stroke ? (SW * w) / 2 : 0;
        x0 = Math.min(x0, b.x - half); y0 = Math.min(y0, b.y - half);
        x1 = Math.max(x1, b.x + b.width + half); y1 = Math.max(y1, b.y + b.height + half);
      }
      if (x1 > x0 && y1 > y0) bb = { x: x0, y: y0, width: x1 - x0, height: y1 - y0 };
    } catch (e) { /* 測れないときは 24×24 のまま */ }
    const size = Math.max(bb.width, bb.height) + 0.4;
    const box = { x: bb.x + bb.width / 2 - size / 2, y: bb.y + bb.height / 2 - size / 2, size };
    boxes.set(key, box);
    return box;
  }

  // 線の太さは表示の大きさに対して一定 (枠いっぱいに拡大しても太くなりすぎない)
  function body(key, bx) {
    const unit = (SW * bx.size) / 24;
    return ICONS[key].map(([d, fill, stroke, w = 1]) =>
      `<path d="${d}" fill="${fill || 'none'}"` +
      (stroke ? ` stroke="${stroke}" stroke-width="${(unit * w).toFixed(3)}" stroke-linecap="round" stroke-linejoin="round"` : '') +
      '/>').join('');
  }
  function svg(patch, size = 18) {
    const key = keyOf(patch);
    const bx = boxOf(key);
    const vb = [bx.x, bx.y, bx.size, bx.size].map((v) => v.toFixed(2)).join(' ');
    return `<svg class="ficon" viewBox="${vb}" width="${size}" height="${size}" aria-hidden="true">${body(key, bx)}</svg>`;
  }
  // 単独の SVG ファイル (size px の枠に余白 pad px)
  function svgFile(key, size = 128, pad = 8) {
    const bx = boxOf(key);
    const m = (bx.size * pad) / (size - pad * 2);
    const vb = [bx.x - m, bx.y - m, bx.size + m * 2, bx.size + m * 2].map((v) => +v.toFixed(3)).join(' ');
    return `<svg xmlns="http://www.w3.org/2000/svg" viewBox="${vb}" width="${size}" height="${size}">\n  ` +
      body(key, bx).replace(/\/></g, '/>\n  <') + '\n</svg>\n';
  }

  const cache = new Map();
  function paths(key) {
    if (!cache.has(key)) cache.set(key, ICONS[key].map(([d, fill, stroke, w = 1]) => ({ p: new Path2D(d), fill, stroke, w })));
    return cache.get(key);
  }
  function draw(ctx, patch, x, y, size) {
    const key = keyOf(patch);
    const bx = boxOf(key);
    const k = size / bx.size;
    const unit = (SW * bx.size) / 24;
    ctx.save();
    ctx.translate(x, y);
    ctx.scale(k, k);
    ctx.translate(-bx.x, -bx.y);
    ctx.lineCap = 'round';
    ctx.lineJoin = 'round';
    for (const L of paths(key)) {
      if (L.fill) { ctx.fillStyle = L.fill; ctx.fill(L.p); }
      if (L.stroke) { ctx.strokeStyle = L.stroke; ctx.lineWidth = unit * L.w; ctx.stroke(L.p); }
    }
    ctx.restore();
  }

  return { keyOf, svg, svgFile, draw, boxOf, ICONS, FAMILY };
})();
