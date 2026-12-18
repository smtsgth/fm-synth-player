// DOM の薄い接続部分 (PureScript から使う)
export const qs = (s) => () => {
  const e = document.querySelector(s);
  if (!e) throw new Error('要素がありません: ' + s);
  return e;
};
export const qsNullable = (s) => () => document.querySelector(s);
export const qsa = (s) => () => Array.from(document.querySelectorAll(s));
export const qsaIn = (el) => (s) => () => Array.from(el.querySelectorAll(s));
export const qsIn = (el) => (s) => () => el.querySelector(s);
export const createElement = (tag) => () => document.createElement(tag);
export const createSvg = (tag) => () => document.createElementNS('http://www.w3.org/2000/svg', tag);
export const appendChild = (parent) => (child) => () => { parent.appendChild(child); };
export const insertBefore = (parent) => (child) => (ref) => () => { parent.insertBefore(child, ref); };
export const removeEl = (el) => () => { el.remove(); };
export const children = (el) => () => Array.from(el.children);
export const parentEl = (el) => () => el.parentElement;
export const setText = (el) => (s) => () => { if (el.textContent !== s) el.textContent = s; };
export const getText = (el) => () => el.textContent;
export const setHTML = (el) => (s) => () => { el.innerHTML = s; };
export const setAttr = (el) => (k) => (v) => () => { el.setAttribute(k, v); };
export const getAttr = (el) => (k) => () => el.getAttribute(k) ?? '';
export const removeAttr = (el) => (k) => () => { el.removeAttribute(k); };
export const setStyle = (el) => (k) => (v) => () => { el.style.setProperty(k, v); };
export const setClass = (el) => (c) => (on) => () => { el.classList.toggle(c, on); };
export const hasClass = (el) => (c) => () => el.classList.contains(c);
export const setClassName = (el) => (c) => () => { el.className = c; };
export const getValue = (el) => () => el.value;
export const setValue = (el) => (v) => () => { if (el.value !== v) el.value = v; };
export const getChecked = (el) => () => !!el.checked;
export const setChecked = (el) => (v) => () => { el.checked = v; };
export const setDisabled = (el) => (v) => () => { el.disabled = v; };
export const setHidden = (el) => (v) => () => { el.hidden = v; };
export const getData = (el) => (k) => () => el.dataset[k] ?? '';
export const setData = (el) => (k) => (v) => () => { el.dataset[k] = v; };
export const setTitle = (el) => (v) => () => { el.title = v; };
export const focus = (el) => () => { el.focus({ preventScroll: true }); };
export const blur = (el) => () => { el.blur(); };
export const scrollIntoView = (el) => () => { el.scrollIntoView({ behavior: 'smooth' }); };
export const scrollIntoViewNearest = (el) => () => { el.scrollIntoView({ block: 'nearest' }); };
export const rect = (el) => () => { const r = el.getBoundingClientRect(); return { left: r.left, top: r.top, width: r.width, height: r.height }; };
export const clientWidth = (el) => () => el.clientWidth;
export const clientHeight = (el) => () => el.clientHeight;
export const offsetWidth = (el) => () => el.offsetWidth;
export const offsetHeight = (el) => () => el.offsetHeight;
export const scrollWidth = (el) => () => el.scrollWidth;
export const scrollLeft = (el) => () => el.scrollLeft;
export const scrollTop = (el) => () => el.scrollTop;
export const setScrollLeft = (el) => (v) => () => { el.scrollLeft = v; };
export const setScrollTop = (el) => (v) => () => { el.scrollTop = v; };
export const isSameEl = (a) => (b) => a === b;
export const activeElement = () => document.activeElement;
export const tagName = (el) => (el && el.tagName) || '';
export const contains = (a) => (b) => () => !!(a && b && a.contains(b));
export const options = (el) => () => Array.from(el.options || []);
export const addOption = (sel) => (text) => (value) => () => { sel.appendChild(new Option(text, value)); };
export const addOptGroup = (sel) => (label) => () => { const g = document.createElement('optgroup'); g.label = label; sel.appendChild(g); return g; };
export const setOptionText = (sel) => (value) => (text) => () => {
  for (const o of sel.options) if (o.value === value) { o.text = text; break; }
};
export const selectedText = (sel) => () => (sel.selectedOptions[0] ? sel.selectedOptions[0].text : '');
export const getMin = (el) => () => +el.min;
export const getMax = (el) => () => +el.max;
export const dispatch = (el) => (type) => () => { el.dispatchEvent(new Event(type)); };
export const click = (el) => () => { el.click(); };

// イベント
export const on = (el) => (type) => (f) => () => { el.addEventListener(type, (e) => f(e)()); };
export const onActive = (el) => (type) => (f) => () => { el.addEventListener(type, (e) => f(e)(), { passive: false }); };
export const onWindow = (type) => (f) => () => { window.addEventListener(type, (e) => f(e)()); };
export const onDocument = (type) => (f) => () => { document.addEventListener(type, (e) => f(e)()); };
export const preventDefault = (e) => () => { e.preventDefault(); };
export const stopPropagation = (e) => () => { e.stopPropagation(); };
export const evKey = (e) => e.key || '';
export const evCode = (e) => e.code || '';
export const evCtrl = (e) => !!(e.ctrlKey || e.metaKey);
export const evShift = (e) => !!e.shiftKey;
export const evAlt = (e) => !!e.altKey;
export const evRepeat = (e) => !!e.repeat;
export const evX = (e) => e.clientX ?? 0;
export const evY = (e) => e.clientY ?? 0;
export const evButton = (e) => e.button ?? 0;
export const evButtons = (e) => e.buttons ?? 0;
export const evPointerId = (e) => e.pointerId ?? 0;
export const evPointerType = (e) => e.pointerType || 'mouse';
export const evDeltaX = (e) => e.deltaX ?? 0;
export const evDeltaY = (e) => e.deltaY ?? 0;
export const evTarget = (e) => e.target;
export const evDetail = (e) => e.detail;
export const evTouches = (e) => Array.from(e.touches || []).map((t) => ({ x: t.clientX, y: t.clientY, id: t.identifier }));
export const evChangedTouches = (e) => Array.from(e.changedTouches || []).map((t) => ({ x: t.clientX, y: t.clientY, id: t.identifier }));
export const evFiles = (e) => Array.from((e.target && e.target.files) || []);
export const setPointerCapture = (el) => (id) => () => { try { el.setPointerCapture(id); } catch (_) { /* 無視 */ } };
export const releasePointerCapture = (el) => (id) => () => { try { el.releasePointerCapture(id); } catch (_) { /* 無視 */ } };
export const hasPointerCapture = (el) => (id) => () => { try { return el.hasPointerCapture(id); } catch (_) { return false; } };
export const dispatchCustom = (type) => () => { window.dispatchEvent(new Event(type)); };

// window まわり
export const devicePixelRatio = () => window.devicePixelRatio || 1;
export const innerWidth = () => window.innerWidth;
export const requestAnimationFrame = (f) => () => { window.requestAnimationFrame((t) => f(t)()); };
export const setTimeout = (ms) => (f) => () => window.setTimeout(() => f(), ms);
export const clearTimeout = (id) => () => { window.clearTimeout(id); };
export const setInterval = (ms) => (f) => () => window.setInterval(() => f(), ms);
export const clearInterval = (id) => () => { window.clearInterval(id); };
export const nowMs = () => performance.now();
export const lsGet = (k) => () => { try { return localStorage.getItem(k); } catch (_) { return null; } };
export const lsSet = (k) => (v) => () => { try { localStorage.setItem(k, v); return true; } catch (_) { return false; } };
export const confirm = (msg) => () => window.confirm(msg);
export const alert = (msg) => () => { window.alert(msg); };
export const prompt = (msg) => (def) => () => window.prompt(msg, def);
export const observeResize = (el) => (f) => () => { new ResizeObserver(() => f()).observe(el); };
export const setGlobal = (k) => (v) => () => { window[k] = v; };
export const isTouchDevice = () => matchMedia('(pointer: coarse)').matches;

// 追加: 位置・入力欄・ファイル
export const elementFromPoint = (x) => (y) => () => document.elementFromPoint(x, y);
export const closestAttr = (el) => (sel) => (k) => () => {
  const t = el && el.closest ? el.closest(sel) : null;
  return t ? t.getAttribute(k) ?? '' : '';
};
export const docHidden = () => !!document.hidden;
export const evType = (e) => e.type || '';
// 入力欄で文字を打っているところか (鍵盤の PC キー演奏をしない)
export const isTyping = (e) => {
  const t = e.target;
  return !!(t && (t.tagName === 'TEXTAREA' || (t.tagName === 'INPUT' && t.type !== 'range' && t.type !== 'checkbox') || t.tagName === 'SELECT' || t.isContentEditable));
};
export const targetIsRange = (e) => !!(e.target && e.target.type === 'range');
export const insertTab = (el) => () => { el.setRangeText('\t', el.selectionStart, el.selectionEnd, 'end'); };
export const fileName = (f) => f.name || '';
export const readFileBytes = (f) => (k) => () => {
  f.arrayBuffer().then((buf) => k(Array.from(new Uint8Array(buf)))());
};
export const decodeUtf8 = (bytes) => new TextDecoder().decode(new Uint8Array(bytes));
const downloadBlob = (name, blob) => {
  const a = document.createElement('a');
  a.href = URL.createObjectURL(blob);
  a.download = name;
  document.body.appendChild(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(a.href), 5000);
};
export const downloadText = (name) => (text) => (type) => () => { downloadBlob(name, new Blob([text], { type: `${type};charset=utf-8` })); };
export const downloadBytes = (name) => (bytes) => (type) => () => { downloadBlob(name, new Blob([new Uint8Array(bytes)], { type })); };
export const downloadBlobImpl = (name) => (blob) => () => { downloadBlob(name, blob); };
export const textBlobUrl = (text) => (type) => () => URL.createObjectURL(new Blob([text], { type }));
export const bufferBlob = (buf) => (type) => new Blob([buf], { type });

// テキストファイルを取得する (成功: onOk 本文、失敗: onErr 理由)
export const fetchText = (url) => (onOk) => (onErr) => () => {
  fetch(url).then((r) => (r.ok ? r.text() : Promise.reject(new Error('HTTP ' + r.status)))).then((t) => onOk(t)(), (e) => onErr(String(e && e.message ? e.message : e))());
};

export const random = () => Math.random();

