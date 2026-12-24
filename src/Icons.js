// アイコンの図形と対応表 (src/Icons.json)。tools/gen_data.mjs がまとめたものを、ビルドのときに取り込む
import data from '../icons-data.js';

export const iconData = data;

// 絵の範囲 (SVG の getBBox) と Path2D をキャッシュする
// アイコンの絵の範囲 (SVG の getBBox) と Path2D の保存。同じ絵を何度も測る・作ることを避ける
const boxes = new Map();
const paths = new Map();
let probe = null;
// SVG パス d の範囲 (x, y, 幅, 高さ)。画面に出さない小さな SVG に d を入れて測る。測れなければ 24×24 として扱う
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
// SVG パス d の Path2D (キャンバスに描く経路)。同じ d は 1 回だけ作って使い回す
export const cachedPath = (d) => {
  if (!paths.has(d)) paths.set(d, new Path2D(d));
  return paths.get(d);
};

// 開発用ツール (tools/make-icons.js) から楽器アイコンを描けるようにする
// 開発用 (tools/make-icons.js): window.FMIcons にアイコンの名前一覧と、キャンバスへの描画・SVG ファイルの文字列の作成を公開する
export const exposeIconsImpl = (names) => (draw) => (svgFile) => () => {
  window.FMIcons = {
    names,
    draw: (ctx, key, x, y, size) => draw(ctx)(key)(x)(y)(size)(),
    svgFile: (key, size, pad) => svgFile(key)(size)(pad),
  };
};
