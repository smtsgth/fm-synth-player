# WebAssembly の音源

`src/Synth/Engine.purs` の `render` (ボイス 1 つの、4 オペレータの計算) を AssemblyScript に写して WebAssembly にしたものです。
アプリはこれを `output-es/engine-simd.wasm` (SIMD 版) と `output-es/engine.wasm` (SIMD なし版) として作り、`dist/app.js` にバイト列で埋め込みます。
ワークレット (`src/Synth/Worklet.js`) が SIMD 版 → SIMD なし版の順に読み込み、どちらも使えなければ JS の音源で計算します。

## 作り方

`npm run build` の中で自動的に作られます。単独では:

```sh
npm run build:wasm   # wasm/gen.mjs → wasm/assembly/engine.ts, engine-scalar.ts → asc → output-es/*.wasm (定数を読むので spago build の後に)
```

`wasm/assembly/` の `.ts` は生成物です (確認しやすいように置いてあります)。直接は編集せず、`gen.mjs` を直してください。

## 仕組み

- 全ボイスの状態 (`Engine.purs` の「状態の配置」と同じ。ボイス 1 つ = 84 個の f64) は WebAssembly のメモリにあります。
  JS 側の発音・消音・音色の反映は、そのメモリを `Float64Array` として直接読み書きします (`Engine.purs` の `wasmState`)。状態を写し合う必要はありません。
- 1 ブロックの流れ: `clearOut` (出力を 0 に戻す) → `renderSimd` / `renderScalar` を、発音・消音の予約の時刻で区切った区間ごとに呼ぶ → 出力をワークレットのバッファに足す。
- SIMD 版は、鳴っているボイスを番号順に 2 つずつ組にして f64x2 の 2 レーンで同時に計算します (ノイズ波形のボイスは 1 つずつ)。
  足し込みの順序と丸めは変わらないので、結果は JS 版と同じです。
- `Math.pow` / `Math.exp` は JS のものを取り込んで使います (`--use Math=JSMath`)。呼ぶのは区間ごとに 1 回なので、遅くなりません。結果が JS 版とビット単位で一致します。
- 波形表・減衰の表・アルゴリズムの係数は `Engine.purs` が作ったものを、起動時にメモリへ写します (`Engine.purs` の `wasmSetup`)。表の定義は 1 か所のままです。

## メモリの配置

WebAssembly のメモリは 16 ページ (1 MiB) で始め、増やしません (確保をしないので、増やす必要がありません)。
`gen.mjs` の定数で、次のように並べます。先頭の 64 KiB は、将来 AssemblyScript が静的なデータを置いても重ならないようにする余裕です (いまは何も置いていません)。
位置は exports の値 (`ST` `EXP` …) で、JS から読めます。

| 領域 | 先頭 (バイト) | 大きさ | 中身 |
|---|---|---|---|
| (余裕) | 0 | 64 KiB | 使わない |
| `ST` | 65,536 | 177,408 | 全ボイスの状態。f64 が 264 ボイス × 84 個。JS (`Engine.purs`) も、この領域を `Float64Array` として直接読み書きする |
| `EXP` | 242,944 | 49,168 | 減衰 (dB) → 振幅の表。f64 が 6146 個 (1/64 dB 刻みで 0〜6145 番。96 dB = 6144 番より 1 つ先まで作ってある) |
| `ROUT` | 292,112 | 1,024 | アルゴリズムの係数。f64 が 8 アルゴリズム × 16 個 |
| `TAB` | 293,136 | 81,940 | 波形表。f32 が 5 波形 × 4097 個 (1 周期を 4096 に分け、補間のために先頭の値を末尾に重ねてある) |
| `OUTL` | 375,088 | 16,384 | 出力 (左)。f32 が 4096 個。`TAB` の次を 16 バイト境界に切り上げた位置 |
| `OUTR` | 391,472 | 16,384 | 出力 (右)。f32 が 4096 個 |
| `SEED` | 407,856 | 4 | ノイズの乱数 (xorshift32)。i32 が 1 個 |

(モジュールの中に静的なデータ (data セグメント) とヒープはありません。`wasm-dis` で確かめてあります。)
`EXP` `ROUT` `TAB` の長さは `Engine.purs` が作る表 (`expTab` `routing` `tables`) と同じでなければなりません。
食い違うと、表の最後が次の領域に重なります (重なった部分が使われなければ音は変わらないので、出力の比較では見つかりません)。
そのため `npm run test:wasm` が、領域の大きさと表の長さの一致を直接確かめます。

## Engine.purs との対応

`gen.mjs` は `Engine.purs` の計算を、同じ式・同じ順序で写しています。出力が JS 版とビット単位で一致するのは、そのためです。

| `Engine.purs` | `gen.mjs` が作る AssemblyScript |
|---|---|
| `render` (ボイス 1 つ、区間 s〜e) | `render` (1 ボイス) / `render2` (2 ボイス同時。SIMD 版) |
| `opSample` (オペレータ 1 つの 1 サンプル) | テンプレート `op` / `opV` (サンプルループの中に 4 回展開) |
| `opConsts` と render 冒頭の読み込み | テンプレート `load` / `loadV` |
| render 末尾の状態の書き戻し | テンプレート `save` / `saveV` |
| `lfoStep` / `pegStep` | `prep` (LFO とピッチエンベロープ。結果はグローバルの `PM` と `AMATT`) |
| `rnd` | `rnd` (xorshift32。状態は `SEED`) |
| `stageAdd` / `stageMul` / `stageLim` / `nextStage` | 同名の関数 (`stageMul` は、呼ぶ側に展開) |
| `readTab` / `lfoSine` | `lfoSine` と、`op` の中の表の読み出し |
| `process` の、鳴っているボイスを描くループ | `renderScalar` / `renderSimd` |

数値の定義は PureScript の側だけにあります。`gen.mjs` は、定数 (`envMax`・`expSteps`・`tabSize`・`modIndex`・`outScale`・`noiseRate`・フィードバックの係数・エンベロープの段階の番号・状態の配列の項目の位置・アルゴリズムの係数の位置・ボイス数・出力の上限など) を、`spago build` がコンパイルした `Synth.Engine` / `Synth.Types` から読み込んで、生成するソースに書き込みます (`tools/test_wasm.mjs` と `bench/wasm/` も同じ定数を読みます)。

- 波形表・減衰表・アルゴリズム表の中身は、`Engine.purs` が作ったものを `wasmSetup` が写すので、定義は 1 か所です (アルゴリズムのつなぎ方は `src/Presets.purs` の `algorithms`)
- 計算そのもの (式) は `gen.mjs` に写してあるので、`Engine.purs` の式を変えたら `gen.mjs` も直します

## 関連するファイル

| ファイル | 役割 |
|---|---|
| `wasm/gen.mjs` | AssemblyScript のソースを書き出す (この README が説明するもの) |
| `wasm/assembly/engine.ts`, `engine-scalar.ts` | 生成物 (SIMD あり / なし)。確認しやすいように置いてある |
| `wasm/assembly/tsconfig.json` | エディタが AssemblyScript の型 (`i32`・`f64x2` など) を理解するための設定 (ビルドの `asc` には関係しない) |
| `src/Synth/Worklet.js` | ワークレットの中で、`.wasm` を読み込む (`loadWasm`。SIMD 版 → SIMD なし版 → なければ JS) |
| `src/Synth/Engine.purs` / `.js` | 音源。WebAssembly を呼ぶ入口 (状態の共有・表の写し・区間の描画・出力の加算) もここにある |
| `src/Audio.js` | `.wasm` のバイト列をアプリに埋め込み、ワークレットへ渡す。`?wasm=0` で JS だけに切り替える |
| `tools/test_wasm.mjs` | JS・WASM・WASM+SIMD の出力の一致と、メモリ配置の確認 |
| `bench/wasm/` | 速さの比較 |

## 変更するとき

`Engine.purs` の `render` / `opSample` / `process` の計算を変えたら、`gen.mjs` も同じに直して、次を実行します。

```sh
npm run build && npm run test:wasm   # 3 つの音源 (JS・WASM・WASM+SIMD) の出力の一致 (ノイズ・予約の途中のメッセージも含む)
npm run bench:wasm                   # 速さの比較
```

メモリの配置 (`ST` `EXP` `ROUT` `TAB` `OUTL` `OUTR` `SEED`) は `gen.mjs` がボイス数と表の長さから決め、JS からは exports の値で読みます。1 ブロックに描ける最大は `Synth.Types` の `wasmBlockSize` (4096 サンプル) です (それより大きければ JS で計算します)。
