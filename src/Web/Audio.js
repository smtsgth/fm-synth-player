// 別に束ねた音源ワークレット (output-es/fm-worklet.txt) をビルド時に文字列として埋め込む
import source from '../fm-worklet.txt';
export const workletSource = source;

// Web Audio API への薄い接続 (1 つの API を呼ぶだけ。判断や計算は PureScript 側)
export const newAudioContext = () => new AudioContext({ latencyHint: 'interactive' });
export const newOfflineContext = (channels) => (length) => (rate) => () => new OfflineAudioContext(channels, length, rate);
export const state = (ctx) => () => ctx.state;
export const resume = (ctx) => () => { ctx.resume(); };
export const onStateChange = (ctx) => (f) => () => { ctx.onstatechange = () => f(); };
export const currentTime = (ctx) => () => ctx.currentTime;
export const sampleRate = (ctx) => ctx.sampleRate;
export const destination = (ctx) => ctx.destination;
export const connect = (from) => (to) => () => { from.connect(to); };
export const addModuleImpl = (ctx) => (url) => (onError, onSuccess) => {
  ctx.audioWorklet.addModule(url).then(() => onSuccess(), (e) => onError(e instanceof Error ? e : new Error(String(e))));
  return (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess();
};
export const newWorkletNode = (ctx) => (name) => (channels) => (processorOptions) => () =>
  new AudioWorkletNode(ctx, name, { numberOfInputs: 0, numberOfOutputs: 1, outputChannelCount: [channels], processorOptions });
export const postMessage = (node) => (msg) => () => { node.port.postMessage(msg); };
export const newGain = (ctx) => () => ctx.createGain();
export const gainParam = (node) => node.gain;
export const newCompressor = (ctx) => () => ctx.createDynamicsCompressor();
export const compressorParam = (node) => (name) => node[name];
export const setValue = (param) => (v) => () => { param.value = v; };
export const setTargetAtTime = (param) => (v) => (t) => (tc) => () => { param.setTargetAtTime(v, t, tc); };
export const newAnalyser = (ctx) => (fftSize) => () => { const a = ctx.createAnalyser(); a.fftSize = fftSize; return a; };
export const getFloatTimeDomainData = (node) => (buf) => () => { node.getFloatTimeDomainData(buf); };
export const startRenderingImpl = (ctx) => (onError, onSuccess) => {
  ctx.startRendering().then(onSuccess, (e) => onError(e instanceof Error ? e : new Error(String(e))));
  return (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess();
};
export const numberOfChannels = (buf) => buf.numberOfChannels;
export const bufferLength = (buf) => buf.length;
export const bufferSampleRate = (buf) => buf.sampleRate;
export const getChannelData = (buf) => (ch) => () => buf.getChannelData(ch);
