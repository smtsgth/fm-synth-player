// Canvas 2D の薄い接続部分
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
