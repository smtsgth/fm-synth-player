// 別に束ねた音源ワークレット (output-es/fm-worklet.txt) をビルド時に文字列として埋め込む
import source from '../fm-worklet.txt';
export const workletSource = source;
// WebAssembly の音源 (wasm/ をビルドしたもの) をバイト列として埋め込む。SIMD 版と、SIMD に対応しない環境向けの版
import wasmSimd from '../engine-simd.wasm';
import wasmScalar from '../engine.wasm';

// Web Audio API への薄い接続 (1 つの API を呼ぶだけ。判断や計算は PureScript 側)
// AudioContext を作る。latencyHint を interactive にして、鍵盤を押してから鳴るまでの遅れを小さくする
export const newAudioContext = () => new AudioContext({ latencyHint: 'interactive' });
// オフライン (WAV 書き出し用) のコンテキスト。チャンネル数・長さ (サンプル)・サンプルレート。実時間ではなく、できるだけ速く計算する
export const newOfflineContext = (channels) => (length) => (rate) => () => new OfflineAudioContext(channels, length, rate);
export const state = (ctx) => () => ctx.state;
// 音声を始める (ブラウザはユーザー操作の後でないと音を出せないので、操作の中で呼ぶ)
export const resume = (ctx) => () => { ctx.resume(); };
// コンテキストの状態 (running / suspended など) が変わったときに呼ぶ関数を登録する
export const onStateChange = (ctx) => (f) => () => { ctx.onstatechange = () => f(); };
export const currentTime = (ctx) => () => ctx.currentTime;
export const sampleRate = (ctx) => ctx.sampleRate;
export const destination = (ctx) => ctx.destination;
export const connect = (from) => (to) => () => { from.connect(to); };
// 音源ワークレットのコードを読み込む。Aff (非同期処理) にするため、(失敗の関数, 成功の関数) を受け取る形で書く。
// 戻り値はキャンセル用の関数 (何もしない)
export const addModuleImpl = (ctx) => (url) => (onError, onSuccess) => {
  ctx.audioWorklet.addModule(url).then(() => onSuccess(), (e) => onError(e instanceof Error ? e : new Error(String(e))));
  return (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess();
};
// 音源ワークレットのノードを作る。入力なし・出力 1 つ。processorOptions で音色などの初期値をワークレットへ渡す。
// WebAssembly の音源のバイト列も一緒に渡す (読み込めなければワークレットが JS の音源にする)。
// 比べたいときは、ページの URL に ?wasm=0 を付けると JS の音源だけで動く。
// ワークレットが知らせてくる音源の種類 (wasm-simd / wasm / js) は、画面の音声の状態の title と data-engine に出す (WAV 書き出し用の
// オフラインのノードは表示しない)
const wasmEnabled = () => { try { return new URLSearchParams(location.search).get('wasm') !== '0'; } catch (e) { return true; } };
export const newWorkletNode = (ctx) => (name) => (channels) => (processorOptions) => () => {
  const opts = wasmEnabled() ? Object.assign({}, processorOptions, { wasm: { simd: wasmSimd, scalar: wasmScalar } }) : processorOptions;
  const node = new AudioWorkletNode(ctx, name, { numberOfInputs: 0, numberOfOutputs: 1, outputChannelCount: [channels], processorOptions: opts });
  if (!(ctx instanceof OfflineAudioContext)) {
    node.port.onmessage = (e) => {
      if (!e.data || !e.data.engine) return;
      document.documentElement.dataset.engine = e.data.engine;
      const badge = document.getElementById('audioState');
      if (badge) badge.title = '音声合成: ' + ({ 'wasm-simd': 'WebAssembly (SIMD)', wasm: 'WebAssembly', js: 'JavaScript' }[e.data.engine] || e.data.engine);
    };
  }
  return node;
};
// ワークレットへメッセージを送る (構造化複製でコピーされる)
export const postMessage = (node) => (msg) => () => { node.port.postMessage(msg); };
// 音量のノード
export const newGain = (ctx) => () => ctx.createGain();
export const gainParam = (node) => node.gain;
// コンプレッサー (音が大きすぎて割れるのを抑える) のノード
export const newCompressor = (ctx) => () => ctx.createDynamicsCompressor();
// コンプレッサーの設定項目 (threshold・ratio など) を名前で取り出す
export const compressorParam = (node) => (name) => node[name];
// パラメータの値をすぐに変える
export const setValue = (param) => (v) => () => { param.value = v; };
// パラメータを目標値へ滑らかに近づける (tc は時定数。急に変えるとプチッと鳴るのを避ける)
export const setTargetAtTime = (param) => (v) => (t) => (tc) => () => { param.setTargetAtTime(v, t, tc); };
// 波形を読み出すためのノード (オシロスコープ用)
export const newAnalyser = (ctx) => (fftSize) => () => { const a = ctx.createAnalyser(); a.fftSize = fftSize; return a; };
// いまの波形 (時間軸の値) を buf に書き込む
export const getFloatTimeDomainData = (node) => (buf) => () => { node.getFloatTimeDomainData(buf); };
// オフラインの計算を始め、終わったら音のバッファを返す (Aff 用の形)
export const startRenderingImpl = (ctx) => (onError, onSuccess) => {
  ctx.startRendering().then(onSuccess, (e) => onError(e instanceof Error ? e : new Error(String(e))));
  return (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess();
};
export const numberOfChannels = (buf) => buf.numberOfChannels;
export const bufferLength = (buf) => buf.length;
export const bufferSampleRate = (buf) => buf.sampleRate;
export const getChannelData = (buf) => (ch) => () => buf.getChannelData(ch);
