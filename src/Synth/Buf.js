// 型付き配列の最小限の操作 (音源の状態とオーディオバッファ用)
export const newF64 = (n) => () => new Float64Array(n);
export const f32FromArray = (xs) => Float32Array.from(xs);
export const f64FromArray = (xs) => Float64Array.from(xs);
export const rdImpl = (a, i) => a[i];
export const wrImpl = (a, i, x) => { a[i] = x; };
export const addImpl = (a, i, x) => { a[i] += x; };
export const atImpl = (a, i) => a[i];
export const len32 = (a) => a.length;
export const toIdx = (x) => x | 0;
