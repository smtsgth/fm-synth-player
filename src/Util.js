// 小さな補助関数 (文字コード・数値の書式など)
export const codeAt = (i) => (s) => (i >= 0 && i < s.length ? s.charCodeAt(i) : -1);
export const parseFloatImpl = (s) => parseFloat(s);
export const toFixedImpl = (d) => (x) => x.toFixed(d);
export const isFiniteNum = (x) => Number.isFinite(x);
export const sortWithImpl = (cmp) => (xs) => xs.slice().sort((a, b) => cmp(a)(b));
export const jsonStringify = (x) => JSON.stringify(x);
export const jsonStringifyPretty = (x) => JSON.stringify(x, null, 2);
export const fromCharCodes = (xs) => String.fromCharCode(...xs);
export const trimZ = (s) => s.replace(/\.?0+$/, '');
export const numStr = (x) => String(x);
export const utf8Bytes = (s) => Array.from(new TextEncoder().encode(s));
export const readSavedSong = (s) => {
  try {
    const o = JSON.parse(s);
    if (o && typeof o.text === 'string') return { ok: true, text: o.text, dirty: !!o.dirty };
  } catch (e) { /* 壊れたデータは無視 */ }
  return { ok: false, text: '', dirty: false };
};
