import data from '../glyphs.txt';

// 楽譜の記号用フォント (Bravura の一部。base64 の woff2 をビルド時に埋め込む)。読み込めたら onLoaded を呼ぶ
export const loadGlyphFontImpl = (onLoaded) => () => {
  if (typeof FontFace === 'undefined') return;
  const face = new FontFace('ScoreGlyphs', `url(data:font/woff2;base64,${data})`);
  face.load().then(() => { document.fonts.add(face); onLoaded(); }, () => {});
};
