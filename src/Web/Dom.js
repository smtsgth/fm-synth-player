// DOM の薄い接続部分 (PureScript から使う)
// 要素の取得。qs は 1 つ (無ければ例外)、qsa は全部の配列、qsIn は要素の中から探す (無ければ null)
export const qs = (s) => () => {
  const e = document.querySelector(s);
  if (!e) throw new Error('要素がありません: ' + s);
  return e;
};
export const qsa = (s) => () => Array.from(document.querySelectorAll(s));
export const qsIn = (el) => (s) => () => el.querySelector(s);
// 要素の作成・追加・削除・親子の参照
export const createElement = (tag) => () => document.createElement(tag);
export const appendChild = (parent) => (child) => () => { parent.appendChild(child); };
export const removeEl = (el) => () => { el.remove(); };
export const children = (el) => () => Array.from(el.children);
export const parentEl = (el) => () => el.parentElement;
// 文字を設定する。同じ内容のときは書かない (書くだけでレイアウト計算が走るため)
export const setText = (el) => (s) => () => { if (el.textContent !== s) el.textContent = s; };
// HTML を設定する。文字列をそのまま HTML として解釈するので、利用者の入力や外部のデータを入れてはいけない
export const setHTML = (el) => (s) => () => { el.innerHTML = s; };
export const setAttr = (el) => (k) => (v) => () => { el.setAttribute(k, v); };
// スタイルを設定する (CSS 変数 --lit なども可)。setClass はクラスの付け外し、setClassName は全置換
export const setStyle = (el) => (k) => (v) => () => { el.style.setProperty(k, v); };
export const setClass = (el) => (c) => (on) => () => { el.classList.toggle(c, on); };
export const setClassName = (el) => (c) => () => { el.className = c; };
// 入力欄などの値の読み書き。setValue は同じ値なら書かない (カーソル位置が飛ぶのを防ぐ)
export const getValue = (el) => () => el.value;
export const setValue = (el) => (v) => () => { if (el.value !== v) el.value = v; };
export const getChecked = (el) => () => !!el.checked;
export const setChecked = (el) => (v) => () => { el.checked = v; };
export const setDisabled = (el) => (v) => () => { el.disabled = v; };
export const setHidden = (el) => (v) => () => { el.hidden = v; };
// data-* 属性の読み書き
export const getData = (el) => (k) => () => el.dataset[k] ?? '';
export const setData = (el) => (k) => (v) => () => { el.dataset[k] = v; };
export const setTitle = (el) => (v) => () => { el.title = v; };
// フォーカス (preventScroll: 画面が勝手にスクロールしない)
export const focus = (el) => () => { el.focus({ preventScroll: true }); };
export const blur = (el) => () => { el.blur(); };
// 要素が見える位置まで滑らかにスクロールする
export const scrollIntoView = (el) => () => { el.scrollIntoView({ behavior: 'smooth' }); };
// 画面上の位置と大きさ (getBoundingClientRect)。マウス座標をキャンバス内の座標にするのに使う
export const rect = (el) => () => { const r = el.getBoundingClientRect(); return { left: r.left, top: r.top, width: r.width, height: r.height }; };
// 大きさとスクロール位置。clientWidth は枠・スクロールバーを除いた内側、offsetWidth は枠込み
export const clientWidth = (el) => () => el.clientWidth;
export const clientHeight = (el) => () => el.clientHeight;
export const offsetWidth = (el) => () => el.offsetWidth;
export const offsetHeight = (el) => () => el.offsetHeight;
export const scrollLeft = (el) => () => el.scrollLeft;
export const scrollTop = (el) => () => el.scrollTop;
export const setScrollLeft = (el) => (v) => () => { el.scrollLeft = v; };
export const setScrollTop = (el) => (v) => () => { el.scrollTop = v; };
export const isSameEl = (a) => (b) => a === b;
export const activeElement = () => document.activeElement;
export const contains = (a) => (b) => () => !!(a && b && a.contains(b));
// <select> の項目の取得・追加 (addOption)、グループの追加 (addOptGroup)、表示文字の変更
export const options = (el) => () => Array.from(el.options || []);
export const addOption = (sel) => (text) => (value) => () => { sel.appendChild(new Option(text, value)); };
export const addOptGroup = (sel) => (label) => () => { const g = document.createElement('optgroup'); g.label = label; sel.appendChild(g); return g; };
export const setOptionText = (sel) => (value) => (text) => () => {
  for (const o of sel.options) if (o.value === value) { o.text = text; break; }
};
export const selectedText = (sel) => () => (sel.selectedOptions[0] ? sel.selectedOptions[0].text : '');
export const getMin = (el) => () => +el.min;
export const getMax = (el) => () => +el.max;
// イベントを発火する (値を変えたあと、change を待っている処理に知らせる)
export const dispatch = (el) => (type) => () => { el.dispatchEvent(new Event(type)); };
export const click = (el) => () => { el.click(); };

// イベント
// イベントの登録。リスナーは (イベント) → Effect の関数。passive にしない onActive は、中で preventDefault したいときに使う (タッチ・ホイール)
export const on = (el) => (type) => (f) => () => { el.addEventListener(type, (e) => f(e)()); };
export const onActive = (el) => (type) => (f) => () => { el.addEventListener(type, (e) => f(e)(), { passive: false }); };
export const onWindow = (type) => (f) => () => { window.addEventListener(type, (e) => f(e)()); };
export const preventDefault = (e) => () => { e.preventDefault(); };
export const stopPropagation = (e) => () => { e.stopPropagation(); };
// イベントの値の読み出し。evKey は入力された文字、evCode はキーの物理的な位置 (配列に依らず "KeyZ" など)。
// evCtrl は Ctrl か Command (Mac) のどちらか
export const evKey = (e) => e.key || '';
export const evCode = (e) => e.code || '';
export const evCtrl = (e) => !!(e.ctrlKey || e.metaKey);
export const evShift = (e) => !!e.shiftKey;
export const evAlt = (e) => !!e.altKey;
export const evRepeat = (e) => !!e.repeat;
export const evX = (e) => e.clientX ?? 0;
export const evY = (e) => e.clientY ?? 0;
export const evButton = (e) => e.button ?? 0;
export const evPointerId = (e) => e.pointerId ?? 0;
export const evPointerType = (e) => e.pointerType || 'mouse';
export const evDeltaX = (e) => e.deltaX ?? 0;
export const evDeltaY = (e) => e.deltaY ?? 0;
export const evTarget = (e) => e.target;
export const evFiles = (e) => Array.from((e.target && e.target.files) || []);
// ポインタを要素に捕まえる (指やマウスが要素の外へ出ても、離すまでイベントを受け取る)。捕まえられない状況でも例外にしない
export const setPointerCapture = (el) => (id) => () => { try { el.setPointerCapture(id); } catch (_) { /* 無視 */ } };
export const releasePointerCapture = (el) => (id) => () => { try { el.releasePointerCapture(id); } catch (_) { /* 無視 */ } };
export const hasPointerCapture = (el) => (id) => () => { try { return el.hasPointerCapture(id); } catch (_) { return false; } };

// window まわり
// 画面の倍率 (高精細画面で 2 など)。キャンバスの画素数を決めるのに使う
export const devicePixelRatio = () => window.devicePixelRatio || 1;
// 次の描画の直前に呼ぶ (画面の更新ループ用。約 60 回/秒)
export const requestAnimationFrame = (f) => () => { window.requestAnimationFrame((t) => f(t)()); };
// タイマー。ID を返し、clearTimeout・clearInterval で止められる
export const setTimeout = (ms) => (f) => () => window.setTimeout(() => f(), ms);
export const clearTimeout = (id) => () => { window.clearTimeout(id); };
export const setInterval = (ms) => (f) => () => window.setInterval(() => f(), ms);
export const clearInterval = (id) => () => { window.clearInterval(id); };
// localStorage の読み書き。使えない環境 (プライベートモードなど) では例外を握りつぶし、読めなければ null・書けなければ false
export const lsGet = (k) => () => { try { return localStorage.getItem(k); } catch (_) { return null; } };
export const lsSet = (k) => (v) => () => { try { localStorage.setItem(k, v); return true; } catch (_) { return false; } };
export const confirm = (msg) => () => window.confirm(msg);
export const alert = (msg) => () => { window.alert(msg); };
export const prompt = (msg) => (def) => () => window.prompt(msg, def);
// 要素の大きさが変わったときに呼ぶ (ResizeObserver。毎フレーム測るより軽い)
export const observeResize = (el) => (f) => () => { new ResizeObserver(() => f()).observe(el); };
// window にグローバルの値を置く (開発・テスト用)
export const setGlobal = (k) => (v) => () => { window[k] = v; };

// 追加: 位置・入力欄・ファイル
// 画面の座標にある一番上の要素 (指を動かしたとき、どの鍵の上にいるかを調べる)
export const elementFromPoint = (x) => (y) => () => document.elementFromPoint(x, y);
// el から親へたどって、セレクタに合う最初の要素の属性 k (無ければ空文字)
export const closestAttr = (el) => (sel) => (k) => () => {
  const t = el && el.closest ? el.closest(sel) : null;
  return t ? t.getAttribute(k) ?? '' : '';
};
// タブが隠れているか (隠れているとタイマーが間引かれるので、再生の先読みを多くする)
export const docHidden = () => !!document.hidden;
// イベントの種類 (pointerup など)
export const evType = (e) => e.type || '';
// 入力欄で文字を打っているところか (鍵盤の PC キー演奏をしない)
export const isTyping = (e) => {
  const t = e.target;
  return !!(t && (t.tagName === 'TEXTAREA' || (t.tagName === 'INPUT' && t.type !== 'range' && t.type !== 'checkbox') || t.tagName === 'SELECT' || t.isContentEditable));
};
// イベントの対象がスライダー (range) か
export const targetIsRange = (e) => !!(e.target && e.target.type === 'range');
// テキスト欄のカーソル位置にタブ文字を入れる (Tab キーで入力欄から出ないように)
export const insertTab = (el) => () => { el.setRangeText('\t', el.selectionStart, el.selectionEnd, 'end'); };
export const fileName = (f) => f.name || '';
// ファイルの中身をバイト列 (数の配列) で読む。読み終えたら k を呼ぶ
export const readFileBytes = (f) => (k) => () => {
  f.arrayBuffer().then((buf) => k(Array.from(new Uint8Array(buf)))());
};
// バイト列 → UTF-8 の文字列
export const decodeUtf8 = (bytes) => new TextDecoder().decode(new Uint8Array(bytes));
// ファイルとして保存させる。見えないリンクを作って押し、5 秒後に一時 URL を解放する
const downloadBlob = (name, blob) => {
  const a = document.createElement('a');
  a.href = URL.createObjectURL(blob);
  a.download = name;
  document.body.appendChild(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(a.href), 5000);
};
// テキストを保存 (文字コードは UTF-8)。downloadBytes はバイト列、downloadBlobImpl は作っておいた Blob を保存
export const downloadText = (name) => (text) => (type) => () => { downloadBlob(name, new Blob([text], { type: `${type};charset=utf-8` })); };
export const downloadBytes = (name) => (bytes) => (type) => () => { downloadBlob(name, new Blob([new Uint8Array(bytes)], { type })); };
export const downloadBlobImpl = (name) => (blob) => () => { downloadBlob(name, blob); };
// 文字列から一時的な URL (blob:) を作る。ワークレットのコードを読み込むのに使う。作った URL は解放しない (アプリの間ずっと使うため)
export const textBlobUrl = (text) => (type) => () => URL.createObjectURL(new Blob([text], { type }));
// 文字列を data: URL (中身をそのまま書き込んだ URL) にする。Blob URL のワークレットを読み込めないとき (file:// で開いた Chromium 系のブラウザ) に使う
export const textDataUrl = (text) => (type) => `data:${type};charset=utf-8,${encodeURIComponent(text)}`;
// ArrayBuffer から Blob を作る (WAV の保存用)
export const bufferBlob = (buf) => (type) => new Blob([buf], { type });

// テキストファイルを取得する (成功: onOk 本文、失敗: onErr 理由)
// テキストを取得する (成功なら onOk に本文、失敗なら onErr に理由)。cache: no-cache で、毎回サーバーに更新がないか確かめる (曲のファイルを直したのに古いまま、を防ぐ)
export const fetchText = (url) => (onOk) => (onErr) => () => {
  fetch(url, { cache: 'no-cache' }).then((r) => (r.ok ? r.text() : Promise.reject(new Error('HTTP ' + r.status)))).then((t) => onOk(t)(), (e) => onErr(String(e && e.message ? e.message : e))());
};

// 乱数 (0 以上 1 未満)
export const random = () => Math.random();

// テスト用: window.FMScore.score で今の楽譜を見られるようにする
// テスト用: window.FMScore.score で、いまの楽譜を読めるようにする (読むたびに get を呼んで最新を返す)
export const setScoreGlobal = (get) => () => {
  const g = window.FMScore || (window.FMScore = {});
  Object.defineProperty(g, 'score', { get: () => get(), configurable: true });
};

// 無効か、項目の文字を読む
export const isDisabled = (el) => () => !!el.disabled;
export const textOf = (el) => () => el.text !== undefined ? el.text : el.textContent;

// ================================================================== Canvas 2D の薄い接続部分
export const getContext = (cv) => () => cv.getContext('2d');
export const newCanvas = () => document.createElement('canvas');
// 画素数を変える (同じ値のときは変えない。変えると描いた内容が消えるため)
export const setCanvasSize = (cv) => (w) => (h) => () => { if (cv.width !== w) cv.width = w; if (cv.height !== h) cv.height = h; };
// 描き方の設定 (塗りの色・線の色・線の太さ・フォント・文字の位置・線の端と角)
export const setFill = (c) => (s) => () => { c.fillStyle = s; };
export const setStroke = (c) => (s) => () => { c.strokeStyle = s; };
export const setLineWidth = (c) => (w) => () => { c.lineWidth = w; };
export const setFont = (c) => (f) => () => { c.font = f; };
export const setTextAlign = (c) => (a) => () => { c.textAlign = a; };
export const setTextBaseline = (c) => (a) => () => { c.textBaseline = a; };
export const setLineCap = (c) => (a) => () => { c.lineCap = a; };
export const setLineJoin = (c) => (a) => () => { c.lineJoin = a; };
// 四角形の描画 (fillRect 塗る / strokeRect 線 / clearRect 消す)
export const fillRect = (c) => (x) => (y) => (w) => (h) => () => { c.fillRect(x, y, w, h); };
export const strokeRect = (c) => (x) => (y) => (w) => (h) => () => { c.strokeRect(x, y, w, h); };
export const clearRect = (c) => (x) => (y) => (w) => (h) => () => { c.clearRect(x, y, w, h); };
// 経路 (パス) の作成。beginPath で始め、moveTo・lineTo・arc などで形を作り、fill か stroke で描く
export const beginPath = (c) => () => { c.beginPath(); };
export const closePath = (c) => () => { c.closePath(); };
export const moveTo = (c) => (x) => (y) => () => { c.moveTo(x, y); };
export const lineTo = (c) => (x) => (y) => () => { c.lineTo(x, y); };
export const arc = (c) => (x) => (y) => (r) => (a0) => (a1) => () => { c.arc(x, y, r, a0, a1); };
export const arcTo = (c) => (x1) => (y1) => (x2) => (y2) => (r) => () => { c.arcTo(x1, y1, x2, y2, r); };
export const quadTo = (c) => (cx) => (cy) => (x) => (y) => () => { c.quadraticCurveTo(cx, cy, x, y); };
export const rectPath = (c) => (x) => (y) => (w) => (h) => () => { c.rect(x, y, w, h); };
export const fill = (c) => () => { c.fill(); };
export const stroke = (c) => () => { c.stroke(); };
export const clip = (c) => () => { c.clip(); };
// 文字を描く (x・y は textAlign と textBaseline の基準)
export const fillText = (c) => (s) => (x) => (y) => () => { c.fillText(s, x, y); };
// 文字の幅を測る
export const measureText = (c) => (s) => () => c.measureText(s).width;
// 描画の設定 (色・変換・切り抜き) の保存と復元。save → 設定を変えて描く → restore
export const save = (c) => () => { c.save(); };
export const restore = (c) => () => { c.restore(); };
export const translate = (c) => (x) => (y) => () => { c.translate(x, y); };
export const scale = (c) => (x) => (y) => () => { c.scale(x, y); };
// 座標変換を直接設定する (a, b, c, d, e, f)。高解像度画面では dpr 倍の拡大を設定する
export const setTransform = (c) => (a) => (b) => (cc) => (d) => (e) => (f) => () => { c.setTransform(a, b, cc, d, e, f); };
// 別のキャンバスの内容を貼り付ける (下地を溜めたキャンバスを、毎フレームそのまま描き戻すのに使う)
export const drawCanvas = (c) => (src) => (x) => (y) => () => { c.drawImage(src, x, y); };
// Path2D (作っておいた経路) で塗る・線を引く
export const fillPath = (c) => (p) => () => { c.fill(p); };
export const strokePath = (c) => (p) => () => { c.stroke(p); };
