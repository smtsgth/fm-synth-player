// JS 版の音源をまとめるための入口 (ベンチ専用。bench.mjs が esbuild でこのファイルをまとめて、build/jsengine.mjs を作る)
//
// PureScript のコンパイル結果 (output-es/) は小さなモジュールが何百も分かれているので、そのまま読み込むと、
// 本番 (esbuild が 1 つにまとめ、--minify-syntax --minify-whitespace で縮める) とは速さの条件が変わってしまう。
// 本番と同じ設定でまとめ直して、ベンチの JS 版を本番に近い条件にそろえる。ここに書いた名前だけが、まとめたファイルから使える。

// 音源 (Synth.Engine) から、ベンチが使うものだけ:
//   create   エンジンを作る (create(サンプルレート)(Maybe の WebAssembly)(オプション)())
//   process  1 ブロックを描く (process(エンジン)(左)(右)(ブロック先頭のサンプルフレーム)())
//   runDue   予約の時刻になったものを処理する (t=0 の発音だけ先に処理して、状態を作るのに使う)
//   noteOff  (予備。いまのベンチは、消音を予約のイベントで行うので直接は呼ばない)
//   tables / expTab / routing   波形表・減衰 (dB) → 振幅の表・アルゴリズムの係数。WebAssembly のメモリへ写すときの元
//   voiceStride / opBase / opStride / oStage   状態の配列の中の位置 (全ノートオフで使う)
export { create, process, runDue, noteOff, tables, expTab, routing, voiceStride, opBase, opStride, oStage } from '../../output-es/Synth.Engine/index.js';
// ボイス数と、エンベロープの段階の番号
export { numVoices, stOff, stRelease } from '../../output-es/Synth.Types/index.js';
// 1 音色のオペレータの数
export { opCount } from '../../output-es/Presets/index.js';
// GM の音色 (0〜127 番) と、その他の音色のバンク
export { presetBank } from '../../output-es/Presets/index.js';
// create の第 2 引数「WebAssembly なし」(Data.Maybe の Nothing)。JS の音源だけで計算させるのに渡す
export { Nothing } from '../../output-es/Data.Maybe/index.js';
