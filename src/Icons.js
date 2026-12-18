// 絵の範囲 (SVG の getBBox) と Path2D をキャッシュする
const boxes = new Map();
const paths = new Map();
let probe = null;
export const pathBBox = (d) => {
  if (boxes.has(d)) return boxes.get(d);
  let r = { x: 0, y: 0, width: 24, height: 24 };
  try {
    if (!probe) {
      probe = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
      probe.setAttribute('style', 'position:absolute;left:-9999px;top:0;width:24px;height:24px;visibility:hidden');
      probe.innerHTML = '<path/>';
      document.body.appendChild(probe);
    }
    probe.firstChild.setAttribute('d', d);
    const b = probe.firstChild.getBBox();
    r = { x: b.x, y: b.y, width: b.width, height: b.height };
  } catch (e) { /* 測れないときは 24×24 */ }
  boxes.set(d, r);
  return r;
};
export const cachedPath = (d) => {
  if (!paths.has(d)) paths.set(d, new Path2D(d));
  return paths.get(d);
};

// 開発用ツール (tools/make-icons.js) から楽器アイコンを描けるようにする
export const exposeIconsImpl = (names) => (draw) => (svgFile) => () => {
  window.FMIcons = {
    names,
    draw: (ctx, key, x, y, size) => draw(ctx)(key)(x)(y)(size)(),
    svgFile: (key, size, pad) => svgFile(key)(size)(pad),
  };
};
