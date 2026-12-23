# WebAssembly の音源

`src/Synth/Engine.purs` の `render` (ボイス 1 つの、4 オペレータの計算) を AssemblyScript に写して WebAssembly にしたものです。
アプリはこれを `output-es/engine-simd.wasm` (SIMD 版) と `output-es/engine.wasm` (SIMD なし版) として作り、`dist/app.js` にバイト列で埋め込みます。
ワークレット (`src/Synth/Worklet.js`) が SIMD 版 → SIMD なし版の順に読み込み、どちらも使えなければ JS の音源で計算します。

## 作り方

`npm run build` の中で自動的に作られます。単独では:

```sh
npm run build:wasm   # wasm/gen.mjs → wasm/assembly/engine.ts, engine-scalar.ts → asc → output-es/*.wasm
```

`wasm/assembly/` の `.ts` は生成物です (確認しやすいように置いてあります)。直接は編集せず、`gen.mjs` を直してください。

## 仕組み

- 全ボイスの状態 (`Engine.purs` の「状態の配置」と同じ。ボイス 1 つ = 84 個の f64) は WebAssembly のメモリにあります。
  JS 側の発音・消音・音色の反映は、そのメモリを `Float64Array` として直接読み書きします (`Synth.Wasm.stateOf`)。状態を写し合う必要はありません。
- 1 ブロックの流れ: `clearOut` (出力を 0 に戻す) → `renderSimd` / `renderScalar` を、発音・消音の予約の時刻で区切った区間ごとに呼ぶ → 出力をワークレットのバッファに足す。
- SIMD 版は、鳴っているボイスを番号順に 2 つずつ組にして f64x2 の 2 レーンで同時に計算します (ノイズ波形のボイスは 1 つずつ)。
  足し込みの順序と丸めは変わらないので、結果は JS 版と同じです。
- `Math.pow` / `Math.exp` は JS のものを取り込んで使います (`--use Math=JSMath`)。呼ぶのは区間ごとに 1 回なので、遅くなりません。結果が JS 版とビット単位で一致します。
- 波形表・減衰の表・アルゴリズムの係数は `Engine.purs` が作ったものを、起動時にメモリへ写します (`Synth.Wasm.setup`)。表の定義は 1 か所のままです。

## 変更するとき

`Engine.purs` の `render` / `opSample` / `process` の計算を変えたら、`gen.mjs` も同じに直して、次を実行します。

```sh
npm run build && npm run test:wasm   # 3 つの音源 (JS・WASM・WASM+SIMD) の出力の一致 (ノイズ・予約の途中のメッセージも含む)
npm run bench:wasm                   # 速さの比較
```

メモリの配置 (`ST` `EXP` `ROUT` `TAB` `OUTL` `OUTR` `SEED`) は `gen.mjs` の定数で決まり、JS からは exports の値で読みます。1 ブロックに描ける最大は 4096 サンプルです (それより大きければ JS で計算します)。
