// 小さな補助関数 (文字コード・数値の書式など)
export const codeAt = (i) => (s) => (i >= 0 && i < s.length ? s.charCodeAt(i) : -1);
export const parseFloatImpl = (s) => parseFloat(s);
export const toFixedImpl = (d) => (x) => x.toFixed(d);
export const isFiniteNum = (x) => Number.isFinite(x);
export const sortByNumImpl = (f) => (xs) => xs.slice().sort((a, b) => f(a) - f(b));
export const sortWithImpl = (cmp) => (xs) => xs.slice().sort((a, b) => cmp(a)(b));
export const jsonStringify = (x) => JSON.stringify(x);
export const jsonStringifyPretty = (x) => JSON.stringify(x, null, 2);
export const fromCharCodes = (xs) => String.fromCharCode(...xs);
export const unsafeLog = (x) => () => console.log(x);
export const trimZ = (s) => s.replace(/\.?0+$/, '');
export const numStr = (x) => String(x);
