// 開発用ツール (tools/make-icons.js) から楽器アイコンを描けるようにする
export const exposeIcons = (names) => (draw) => (svgFile) => () => {
  window.FMIcons = {
    names,
    draw: (ctx, key, x, y, size) => draw(ctx)(key)(x)(y)(size)(),
    svgFile: (key, size, pad) => svgFile(key)(size)(pad),
  };
};
