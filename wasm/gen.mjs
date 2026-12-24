// =====================================================================================================================
// WebAssembly の音源 (AssemblyScript のソース) を作るスクリプト
// =====================================================================================================================
//
// 【何をするか】
//   wasm/assembly/ に、AssemblyScript (TypeScript に似た、WebAssembly 向けの言語) のソースを 2 つ書き出す。
//     engine.ts         SIMD 版を含む。renderScalar / processBlock (1 ボイスずつ計算) と、
//                       renderSimd / processBlockSimd (2 ボイスを同時に計算) の両方を持つ
//     engine-scalar.ts  SIMD を含まない。SIMD に対応していない古いブラウザ向け
//                       (SIMD の命令を含むモジュールは、そういうブラウザでは読み込み自体に失敗するので、別のモジュールとして用意しておく)
//   できたソースは、npm run build:wasm の中で asc (AssemblyScript のコンパイラ) が .wasm にし、アプリに埋め込まれる (wasm/README.md 参照)。
//   生成物の .ts は、中身を確かめやすいように git にも置いてある。直接は編集せず、このスクリプトを直す。
//
// 【何を写したか】
//   src/Synth/Engine.purs の、音を作る計算の部分を 1 対 1 で写したもの。次の対応がある。
//
//     Engine.purs                                       生成される AssemblyScript
//     -----------------------------------------------   -----------------------------------------------------
//     render (ボイス 1 つの、区間 s〜e の計算)             render (1 ボイス) / render2 (2 ボイス同時。SIMD 版)
//     opSample (オペレータ 1 つの 1 サンプル)              テンプレート op / opV (render の中に 4 回展開される)
//     opConsts (区間のあいだ変わらない値を読む)            テンプレート load / loadV
//     (render の最後の、状態の書き戻し)                    テンプレート save / saveV
//     lfoStep / pegStep (LFO・ピッチエンベロープ)          prep
//     rnd (ノイズの乱数)                                  rnd
//     stageAdd / stageMul / stageLim / nextStage         同名の関数 (stageMul は、ad / mu / li の更新の中に展開してある)
//     readTab / lfoSine (波形表の線形補間)                lfoSine と、op の中の表の読み出し
//     process の内側のループ (鳴っているボイスだけ描く)      renderScalar / renderSimd
//
//   ここの計算を変えるときは Engine.purs も、Engine.purs を変えたときはここも、必ず同じに直す。
//   直したら npm run build && npm run test:wasm で、JS 版との出力の一致を確かめる。
//
// 【出力が JS 版とビット単位で一致する理由】
//   JS の数値は倍精度 (f64) で、WebAssembly の f64 も同じ IEEE 754 の演算なので、同じ式を同じ順序で計算すれば同じ結果になる。そのために:
//   ・式の結合順序を変えない (a * b + c * d や a + b + c の括弧の位置は Engine.purs のまま)
//   ・積和演算 (FMA) を使わない (WebAssembly の標準にはなく、コンパイラも勝手には使わない)
//   ・pow / exp は WebAssembly 内の実装ではなく、JS の Math.pow / Math.exp を取り込んで使う (asc の --use Math=JSMath)。
//     実装が違うと最後の 1 ビットがずれることがある。呼ぶのはボイスの区間ごとに数回だけなので、遅くならない
//   ・出力バッファ (単精度 f32) への足し込みは、ボイスごとに 1 回ずつ f32 に丸める (JS 版の addTo と同じ。SIMD 版も 1 つずつ丸める)
//   ・floor は WebAssembly の命令。<i32> は 0 へ向かう切り捨てで、JS の x | 0 と同じ (値はいつも範囲内)
//
// 【なぜテンプレートで 4 回展開するのか】
//   オペレータ 4 つの計算は同じ形だが、AssemblyScript には「ローカル変数を参照渡しにする」手段がない (クロージャがない)。
//   関数に分けて状態をオブジェクトに入れると、1 サンプルごとにメモリを読み書きすることになり遅い。
//   そこで、オペレータ n の変数名に n を付けた (ph1, ph2, ...) 同じ文を JS のテンプレートで 4 回書き出し、
//   すべての状態をローカル変数 (WebAssembly のレジスタ・スタック) に置いたまま計算させる。
//   Engine.purs の opSample も、同じ理由 (Ref をローカル変数のままにするため) でインライン展開している。
//
// 【変数名の対応】 (n は 1〜4 のオペレータ番号。状態の配列の項目の位置は、生成される .ts の先頭の表を参照)
//   ph  位相 (oPhase)          en  減衰量 dB (oEnv)          sg  段階 (oStage)
//   np  ノイズの位相 (oNph)    nv  ノイズの値 (oNv)
//   inc 位相の増分 (oInc × pm)   ar  アタックの係数 (oArK)
//   dr / sr / rr  DR / SR / RR の 1 サンプルあたりの減衰 dB (oDrD / oSrD / oRrD)
//   sl  サステインレベル dB (oSlDb)   tl  トータルレベル dB (oTlDb)   am  LFO の AM を受ける量 (oAm × amAtt)
//   tab 波形表の開始位置 (oTab)       nz  ノイズ波形か (oNoise)
//   ad / mu / li  今の段階の係数 (Engine.purs の sAdd / sMul / sLim = stageAdd / stageMul / stageLim の値)
//   y   このサンプルの出力           c1〜c4  OP1〜OP4 のこのサンプルの出力
//   m21 など  OP2 が OP1 から受ける変調の強さ (= routing の係数 × modIndex)。m31 は OP3 が OP1 から、m32 は OP3 が OP2 から、…
//   w1〜w4  OP1〜OP4 を出力に足すか (キャリアか)       gL / gR  左右の音量 (パン × 音量 × outScale)
//   fb1 / fb2  OP1 の直前 2 サンプルの出力 (セルフフィードバック用)
//
// 【Engine.purs と共通の数値】 (どちらかを変えたら両方を直す。ここでは数字のまま書いてある)
//   96.0   envMax     これ以上の減衰 (dB) は無音
//   64.0   expSteps   減衰の表は 1/64 dB 刻み
//   4096   tabSize    波形表の 1 周期の分割数 (表は補間用に 4097 要素)
//   2.0    modIndex   フルスケールのモジュレータの出力 = ±2 周期の位相変調
//   0.3    outScale   ボイス全体の基準レベル
//   4.0    noiseRate  ノイズの更新頻度 = オペレータの周波数 × 4
//   0.5    フィードバックの係数 (fbs = vFbs × 0.5)
//   エンベロープの段階の番号 (0 止まっている / 1 アタック / 2 ディケイ / 3 サステイン / 4 リリース)
//   状態の配列の項目の位置 (rd(b + 11) などの数字。Engine.purs の vLfoFreq などの定義と同じ)
//   ボイス数 (264) と 1 ボイスあたりの f64 の数 (84)、オペレータ 1 つあたりの数 (16)
import { writeFileSync } from 'node:fs';

// メモリ配置の大きさ。表の長さは Engine.purs が作るもの (expTab / routing / tables) と一致していなければならない
// (一致は tools/test_wasm.mjs が確かめる)
const NUM_VOICES = 264; // Synth.Types の numVoices
const VOICE_STRIDE = 84; // Engine.purs の voiceStride
const EXP_N = 6146; // expTab の長さ: 0〜6145 番 (96 dB × 64 = 6144 番より、1 つ先まで作ってある)
const ROUT_N = 128; // routing の長さ: 8 アルゴリズム × 16 個
const TAB_N = 5 * 4097; // tables の長さ: 波形 5 種類 × (4096 + 補間用の 1)
const OUT_CAP = 4096; // 出力バッファ 1 本の最大サンプル数 (Worklet.js の OUT_CAP と同じ)

// ---------------------------------------------------------------------------------------------------------------------
// スカラ版 (1 ボイスずつ) のテンプレート
// ---------------------------------------------------------------------------------------------------------------------

// オペレータ n の 1 サンプル分の計算 (Engine.purs の opSample)。render のサンプルループの中に展開される。
// md は、このオペレータへの変調入力 (位相に足す値。単位は周期) を表す式の文字列。
//   OP1 は自分のフィードバック ((fb1 + fb2) * fbs)、OP2〜4 は、前のオペレータの出力に routing の係数を掛けて足したもの。
// 手順: ① エンベロープを 1 サンプル進める → ② 位相 + 変調で波形表を線形補間して読む → ③ 減衰量を振幅にして掛ける
//       → ④ 位相を進める → ⑤ ノイズ波形なら乱数を更新する。
// { } で囲むのは、中の const (g0, e0, x, ...) を、オペレータごとに別の範囲にするため。
const op = (n, md) => `
    // ---- OP${n}
    {
      // ① エンベロープ: 減衰量 (dB) en を、1 サンプルで  e + ad - (e + 1) * mu  に更新する。
      //    アタック (段階 1) は ad = 0・mu = ar で、減衰量が毎サンプル一定の割合で減る (最初は急に、だんだんなだらかに音が立ち上がる)。
      //    それ以外は mu = 0 で、ad = 1 サンプルの減衰 (dB) だけ直線的に増える (振幅では指数的な減衰)。
      //    done は今の段階の終点に着いたか (アタックは 0 dB 以下、ほかは li 以上)。着いたら、次の段階の係数 (ad / mu / li) へ切り替える。
      //    att は、これに TL と LFO のトレモロ (AM) を足した、このサンプルの減衰量 (dB)
      const g0 = sg${n};
      const e0 = en${n};
      const x = e0 + ad${n} - (e0 + 1.0) * mu${n};
      const done = g0 == 1.0 ? x <= li${n} : x >= li${n};
      const e1 = done ? li${n} : x;
      const att = e1 + tl${n} + am${n};
      en${n} = e1;
      if (done) {
        const g1 = nextStage(g0);
        sg${n} = g1;
        ad${n} = stageAdd(g1, dr${n}, sr${n}, rr${n});
        mu${n} = g1 == 1.0 ? ar${n} : 0.0;
        li${n} = stageLim(g1, sl${n});
      }
      // ② 波形表の線形補間: pm = 位相 + 変調 (負にもなるので、floor で 0〜1 に折り返す)。
      //    tx = 表の中の位置 (0〜4096)、ti = その整数部。表は 1 波形あたり 4097 要素 (末尾に先頭の値を重ねてある) なので、次の要素 (ti + 1) も読める
      const p = ph${n};
      const pm = p + (${md});
      const tx = (pm - floor<f64>(pm)) * 4096.0;
      const ti = <i32>tx;
      const tp = TAB + ((tab${n} + ti) << 2);
      const ta = <f64>load<f32>(tp);
      const wv = ta + (<f64>load<f32>(tp, 4) - ta) * (tx - <f64>ti);
      // ③ 出力 y: 止まっている (段階 0) か、減衰が 96 dB 以上なら 0。そうでなければ、
      //    (ノイズ波形なら今のノイズの値、それ以外は ② の波形) × 減衰の表 (1/64 dB 刻み。番号は四捨五入)
      y${n} = (g0 == 0.0 || att >= 96.0) ? 0.0
        : (nz${n} ? nv${n} : wv) * load<f64>(EXP + ((<i32>(att * 64.0 + 0.5)) << 3));
      // ④ 位相を進める (増分 inc は 1 より小さいので、1 周期を超えたら 1 を引くだけでよい)
      const pn = p + inc${n};
      ph${n} = pn >= 1.0 ? pn - 1.0 : pn;
      // ⑤ ノイズ波形: ノイズ用の位相 np を inc × 4 ずつ進め、1 周期ごとに乱数 nv を更新する
      //    (更新の細かさがオペレータの周波数に比例するので、音程のあるざらざらした音になる)
      if (nz${n}) {
        const q = np${n} + inc${n} * 4.0;
        if (q >= 1.0) { np${n} = q - floor<f64>(q); nv${n} = rnd(); }
        else np${n} = q;
      }
    }`;

// 区間の始めに、オペレータ n の値をローカル変数へ読む (Engine.purs の opConsts と、render の「状態をローカル変数へ」)。
// 前半の const は区間のあいだ変わらない値、後半の let は区間のあいだに変わる状態 (終わりに save で書き戻す)。
// v は render の引数 (ボイス番号)、pm と amAtt は prep が計算した、この区間のピッチ倍率と AM の深さ。
const load = (n) => `
  // OP${n} の、区間のあいだ変わらない値 (位相の増分はピッチ倍率 pm を掛けたもの、AM は深さ amAtt を掛けたもの)
  const o${n} = opAt(v, ${n - 1});
  const inc${n} = rd(o${n} + 1) * pm;
  const ar${n} = rd(o${n} + 4);
  const dr${n} = rd(o${n} + 5);
  const sr${n} = rd(o${n} + 6);
  const rr${n} = rd(o${n} + 7);
  const sl${n} = rd(o${n} + 8);
  const tl${n} = rd(o${n} + 9);
  const am${n} = rd(o${n} + 10) * amAtt;
  const tab${n} = <i32>rd(o${n} + 11);
  const nz${n}: bool = rd(o${n} + 12) != 0.0;
  // OP${n} の、区間のあいだに変わる状態。ad / mu / li は今の段階 (sg) の係数
  let ph${n} = rd(o${n});
  let en${n} = rd(o${n} + 2);
  let sg${n} = rd(o${n} + 3);
  let np${n} = rd(o${n} + 13);
  let nv${n} = rd(o${n} + 14);
  let ad${n} = stageAdd(sg${n}, dr${n}, sr${n}, rr${n});
  let mu${n} = sg${n} == 1.0 ? ar${n} : 0.0;
  let li${n} = stageLim(sg${n}, sl${n});
  let y${n} = 0.0;`;

// 区間の終わりに、オペレータ n の変わった状態を配列へ書き戻す (位相・減衰量・段階・ノイズの位相と値)。
// ad / mu / li は段階から作り直せるので、書き戻さない (次の区間の始めに load が作る)
const save = (n) => `
  wr(o${n}, ph${n}); wr(o${n} + 2, en${n}); wr(o${n} + 3, sg${n}); wr(o${n} + 13, np${n}); wr(o${n} + 14, nv${n});`;


// ---------------------------------------------------------------------------------------------------------------------
// SIMD 版: 2 ボイスを f64x2 (倍精度 2 つ入りのベクトル) の 2 レーンで同時に計算する
// ---------------------------------------------------------------------------------------------------------------------
// 方針
//   ・スカラ版と同じ式・同じ順序を、2 ボイス分まとめてベクトル命令に置き換える (op → opV、load → loadV、save → saveV)。
//     変数は v128 (128 ビットのベクトル)。レーン 0 が 1 つ目のボイス (va)、レーン 1 が 2 つ目のボイス (vb)。
//   ・WebAssembly の SIMD には、ベクトルの表引き (gather) の命令がない。波形表と減衰表は、レーンごとにスカラで読んでから
//     ベクトルに組み立てる。スカラ版より 1.1〜1.2 倍しか速くならないのは、主にこのため。
//   ・条件分岐は「マスク」で表す。比較命令は、成り立ったレーンの全ビットを 1 にしたベクトルを返す。
//     v128.bitselect(a, b, mask) は、mask が 1 のレーンでは a、0 のレーンでは b を選ぶ (三項演算子のベクトル版)。
//   ・エンベロープの段階の切り替え (done) は、1 つの音で数回しか起きない。any_true で「どちらかのレーンで起きた」ときだけ、
//     レーンごとにスカラで処理する。
//   ・ノイズ波形のオペレータを持つボイスは、乱数を呼ぶ順序が JS 版と変わらないように、組にせず 1 ボイスずつ計算する。
//   ・出力バッファへの足し込みの順序も保つ: 鳴っているボイスを番号順に見て、隣り合う 2 つを組にする。足し込みは va → vb の順に
//     1 つずつ f32 に丸める (まとめて足すと、丸めが変わって JS 版とずれる)。

// レーン L の段階を次へ進める (スカラ版の if (done) { ... } の中身を、片方のレーンだけに行う)。
// i64x2.extract_lane(done, L) は、そのレーンが「終点に着いた」なら全ビット 1 (0 でない値)
const lane = (n, L) => `
      if (i64x2.extract_lane(done${n}, ${L}) != 0) {
        const g1 = nextStage(f64x2.extract_lane(g0${n}, ${L}));
        sg${n} = f64x2.replace_lane(sg${n}, ${L}, g1);
        ad${n} = f64x2.replace_lane(ad${n}, ${L}, stageAdd(g1, f64x2.extract_lane(dr${n}, ${L}), f64x2.extract_lane(sr${n}, ${L}), f64x2.extract_lane(rr${n}, ${L})));
        mu${n} = f64x2.replace_lane(mu${n}, ${L}, g1 == 1.0 ? f64x2.extract_lane(ar${n}, ${L}) : 0.0);
        li${n} = f64x2.replace_lane(li${n}, ${L}, stageLim(g1, f64x2.extract_lane(sl${n}, ${L})));
      }`;

// オペレータ n の 1 サンプル分を、2 ボイス同時に計算する (op の SIMD 版。手順 ①〜④ は同じ。ノイズ (⑤) は扱わない)
const opV = (n, md) => `
    // ---- OP${n} (2 ボイス同時)
    {
      // ① エンベロープ (op と同じ式。done は、アタックのレーンは「以下」、ほかのレーンは「以上」で判定して bitselect で選ぶ)
      const g0${n} = sg${n};
      const e0 = en${n};
      const x = f64x2.sub(f64x2.add(e0, ad${n}), f64x2.mul(f64x2.add(e0, ONE), mu${n}));
      const done${n} = v128.bitselect(f64x2.le(x, li${n}), f64x2.ge(x, li${n}), f64x2.eq(g0${n}, ONE));
      const e1 = v128.bitselect(li${n}, x, done${n});
      const att = f64x2.add(f64x2.add(e1, tl${n}), am${n});
      en${n} = e1;
      if (v128.any_true(done${n})) {${lane(n, 0)}${lane(n, 1)}
      }
      // ② 波形表の線形補間。tx は 2 レーンぶんの表の中の位置、ti はその整数部 (i32x4 の下位 2 レーン)
      const p = ph${n};
      const pm = f64x2.add(p, ${md});
      const tx = f64x2.mul(f64x2.sub(pm, f64x2.floor(pm)), K4096);
      const ti = i32x4.trunc_sat_f64x2_s_zero(tx);
      // 波形表の読み出し (gather の代わり): レーンごとに、隣り合う 2 つの f32 (a = 表の ti 番目、b = その次) を 8 バイトで読み、
      // [a0 b0 a1 b1] を [a0 a1 b0 b1] に並べ替えて、a と b をそれぞれ倍精度の 2 レーンにする
      let ab = v128.load64_zero(TAB + ((tabA${n} + i32x4.extract_lane(ti, 0)) << 2));
      ab = v128.load64_lane(TAB + ((tabB${n} + i32x4.extract_lane(ti, 1)) << 2), ab, 1);
      const sh = v128.shuffle<i32>(ab, ab, 0, 2, 1, 3);
      const ta = f64x2.promote_low_f32x4(sh);
      const tb = f64x2.promote_low_f32x4(v128.shuffle<i32>(sh, sh, 2, 3, 0, 1));
      const wv = f64x2.add(ta, f64x2.mul(f64x2.sub(tb, ta), f64x2.sub(tx, f64x2.convert_low_i32x4_s(ti))));
      // ③ 減衰 → 振幅の表引き (96 dB 以上は無音にするので、番号は 96 dB で頭打ちにして、表の外を読まないようにする)。
      //    止まっている (段階 0) か 96 dB 以上のレーンの出力は 0 (andnot は a & ~b)
      const ix = i32x4.trunc_sat_f64x2_s_zero(f64x2.add(f64x2.mul(f64x2.min(att, K96), K64), HALF));
      const lin = f64x2(load<f64>(EXP + (i32x4.extract_lane(ix, 0) << 3)), load<f64>(EXP + (i32x4.extract_lane(ix, 1) << 3)));
      const off = v128.or(f64x2.eq(g0${n}, ZERO), f64x2.ge(att, K96));
      y${n} = v128.andnot(f64x2.mul(wv, lin), off);
      // ④ 位相を進める (1 周期を超えたレーンだけ 1 を引く)
      const pn = f64x2.add(p, inc${n});
      ph${n} = v128.bitselect(f64x2.sub(pn, ONE), pn, f64x2.ge(pn, ONE));
    }`;

// 区間の始めに、2 ボイス (va がレーン 0、vb がレーン 1) のオペレータ n の値をベクトルへ読む (load の SIMD 版)。
// pmA / pmB / amA / amB は、prep がボイスごとに計算した、この区間のピッチ倍率と AM の深さ。
// sgA / sgB (段階) だけは、ad / mu / li をレーンごとにスカラで決めるため、スカラのままでも持つ
const loadV = (n) => `
  // OP${n} の、区間のあいだ変わらない値 (レーン 0 = va、レーン 1 = vb)
  const oa${n} = opAt(va, ${n - 1});
  const ob${n} = opAt(vb, ${n - 1});
  const inc${n} = f64x2(rd(oa${n} + 1) * pmA, rd(ob${n} + 1) * pmB);
  const ar${n} = f64x2(rd(oa${n} + 4), rd(ob${n} + 4));
  const dr${n} = f64x2(rd(oa${n} + 5), rd(ob${n} + 5));
  const sr${n} = f64x2(rd(oa${n} + 6), rd(ob${n} + 6));
  const rr${n} = f64x2(rd(oa${n} + 7), rd(ob${n} + 7));
  const sl${n} = f64x2(rd(oa${n} + 8), rd(ob${n} + 8));
  const tl${n} = f64x2(rd(oa${n} + 9), rd(ob${n} + 9));
  const am${n} = f64x2(rd(oa${n} + 10) * amA, rd(ob${n} + 10) * amB);
  const tabA${n} = <i32>rd(oa${n} + 11);
  const tabB${n} = <i32>rd(ob${n} + 11);
  // OP${n} の、区間のあいだに変わる状態
  const sgA${n} = rd(oa${n} + 3);
  const sgB${n} = rd(ob${n} + 3);
  let ph${n} = f64x2(rd(oa${n}), rd(ob${n}));
  let en${n} = f64x2(rd(oa${n} + 2), rd(ob${n} + 2));
  let sg${n} = f64x2(sgA${n}, sgB${n});
  let ad${n} = f64x2(stageAdd(sgA${n}, f64x2.extract_lane(dr${n}, 0), f64x2.extract_lane(sr${n}, 0), f64x2.extract_lane(rr${n}, 0)),
                     stageAdd(sgB${n}, f64x2.extract_lane(dr${n}, 1), f64x2.extract_lane(sr${n}, 1), f64x2.extract_lane(rr${n}, 1)));
  let mu${n} = f64x2(sgA${n} == 1.0 ? f64x2.extract_lane(ar${n}, 0) : 0.0, sgB${n} == 1.0 ? f64x2.extract_lane(ar${n}, 1) : 0.0);
  let li${n} = f64x2(stageLim(sgA${n}, f64x2.extract_lane(sl${n}, 0)), stageLim(sgB${n}, f64x2.extract_lane(sl${n}, 1)));
  let y${n}: v128 = f64x2.splat(0.0);`;

// 区間の終わりに、2 ボイスのオペレータ n の状態 (位相・減衰量・段階) を、それぞれのボイスの配列へ書き戻す (save の SIMD 版)。
// ノイズの位相と値は、SIMD 版が扱うボイスにはノイズ波形がなく、変化しないので書き戻さない
const saveV = (n) => `
  wr(oa${n}, f64x2.extract_lane(ph${n}, 0)); wr(ob${n}, f64x2.extract_lane(ph${n}, 1));
  wr(oa${n} + 2, f64x2.extract_lane(en${n}, 0)); wr(ob${n} + 2, f64x2.extract_lane(en${n}, 1));
  wr(oa${n} + 3, f64x2.extract_lane(sg${n}, 0)); wr(ob${n} + 3, f64x2.extract_lane(sg${n}, 1));`;

// SIMD 版の本体 (engine.ts だけに入る)。render2 が 2 ボイス同時の計算、renderSimd が鳴っているボイスを 2 つずつ組にして呼ぶ入口
const simd = `
// 比較・選択に使うベクトルの定数 (全レーンが同じ値)
const ZERO: v128 = f64x2.splat(0.0);
const ONE: v128 = f64x2.splat(1.0);
const HALF: v128 = f64x2.splat(0.5);
const K64: v128 = f64x2.splat(64.0);
const K96: v128 = f64x2.splat(96.0);
const K4096: v128 = f64x2.splat(4096.0);

// 2 ボイス (va, vb) のサンプル s〜e-1 を出力に足す。ノイズ波形のオペレータは無い前提 (呼ぶ側が確認する)。
// 演算は render と同じ順序・同じ精度 (f64) なので、結果も一致する。出力への足し込みも va → vb の順に 1 つずつ丸める。
// 構成は render と同じ: LFO・ピッチエンベロープ (ボイスごとにスカラ) → 値の読み込み → サンプルループ → 状態の書き戻し
function render2(va: i32, vb: i32, s: i32, e: i32): void {
  // LFO とピッチエンベロープ (ボイスごとにスカラで、区間に 1 回)
  const dt = <f64>(e - s) / SR;
  prep(va, dt);
  const pmA = PM;
  const amA = AMATT;
  prep(vb, dt);
  const pmB = PM;
  const amB = AMATT;
  const ba = va * VS;
  const bb = vb * VS;
${[1, 2, 3, 4].map(loadV).join('')}
  // アルゴリズムの係数 (ボイスごとに違うアルゴリズムでもよいので、レーンごとに読む)。
  // 読み方・意味は render と同じ: m の添字は「変調を受けるオペレータ」「与えるオペレータ」、w は出力に足すか
  const ra = ROUT + ((<i32>rd(ba + 6) * 16) << 3);
  const rb = ROUT + ((<i32>rd(bb + 6) * 16) << 3);
  const fbs = f64x2(rd(ba + 7) * 0.5, rd(bb + 7) * 0.5);
  const gainA = rd(ba + 2) * 0.3;
  const gainB = rd(bb + 2) * 0.3;
  const gL = f64x2(rd(ba + 3) * gainA, rd(bb + 3) * gainB);
  const gR = f64x2(rd(ba + 4) * gainA, rd(bb + 4) * gainB);
  const two = 2.0;
  const m21 = f64x2(load<f64>(ra, 3 * 8) * two, load<f64>(rb, 3 * 8) * two);
  const m31 = f64x2(load<f64>(ra, 6 * 8) * two, load<f64>(rb, 6 * 8) * two);
  const m32 = f64x2(load<f64>(ra, 7 * 8) * two, load<f64>(rb, 7 * 8) * two);
  const m41 = f64x2(load<f64>(ra, 9 * 8) * two, load<f64>(rb, 9 * 8) * two);
  const m42 = f64x2(load<f64>(ra, 10 * 8) * two, load<f64>(rb, 10 * 8) * two);
  const m43 = f64x2(load<f64>(ra, 11 * 8) * two, load<f64>(rb, 11 * 8) * two);
  const w1 = f64x2(load<f64>(ra, 12 * 8), load<f64>(rb, 12 * 8));
  const w2 = f64x2(load<f64>(ra, 13 * 8), load<f64>(rb, 13 * 8));
  const w3 = f64x2(load<f64>(ra, 14 * 8), load<f64>(rb, 14 * 8));
  const w4 = f64x2(load<f64>(ra, 15 * 8), load<f64>(rb, 15 * 8));
  let fb1 = f64x2(rd(ba + 8), rd(bb + 8));
  let fb2 = f64x2(rd(ba + 9), rd(bb + 9));
  // サンプルループ: OP1 → OP4 の順に、2 ボイスぶんを 1 命令で計算する
  for (let i = s; i < e; i++) {
${opV(1, 'f64x2.mul(f64x2.add(fb1, fb2), fbs)')}
    const c1 = y1;
    fb2 = fb1;
    fb1 = c1;
${opV(2, 'f64x2.mul(m21, c1)')}
    const c2 = y2;
${opV(3, 'f64x2.add(f64x2.mul(m31, c1), f64x2.mul(m32, c2))')}
    const c3 = y3;
${opV(4, 'f64x2.add(f64x2.add(f64x2.mul(m41, c1), f64x2.mul(m42, c2)), f64x2.mul(m43, c3))')}
    const c4 = y4;
    // 出力: キャリアを足して左右の音量を掛け、ボイスごとに出力バッファへ足す (レーン 0 → レーン 1 の順に、1 つずつ f32 に丸める)
    const out = f64x2.add(f64x2.add(f64x2.add(f64x2.mul(w1, c1), f64x2.mul(w2, c2)), f64x2.mul(w3, c3)), f64x2.mul(w4, c4));
    const oL = f64x2.mul(out, gL);
    const oR = f64x2.mul(out, gR);
    const pl = OUTL + (i << 2);
    const pr = OUTR + (i << 2);
    let xl = <f32>(<f64>load<f32>(pl) + f64x2.extract_lane(oL, 0));
    xl = <f32>(<f64>xl + f64x2.extract_lane(oL, 1));
    store<f32>(pl, xl);
    let xr = <f32>(<f64>load<f32>(pr) + f64x2.extract_lane(oR, 0));
    xr = <f32>(<f64>xr + f64x2.extract_lane(oR, 1));
    store<f32>(pr, xr);
  }
  // 状態を書き戻し、全オペレータが止まったボイスは空ける (active を 0 にする)
${[1, 2, 3, 4].map(saveV).join('')}
  wr(ba + 8, f64x2.extract_lane(fb1, 0)); wr(bb + 8, f64x2.extract_lane(fb1, 1));
  wr(ba + 9, f64x2.extract_lane(fb2, 0)); wr(bb + 9, f64x2.extract_lane(fb2, 1));
  if (f64x2.extract_lane(sg1, 0) == 0.0 && f64x2.extract_lane(sg2, 0) == 0.0 && f64x2.extract_lane(sg3, 0) == 0.0 && f64x2.extract_lane(sg4, 0) == 0.0) wr(ba, 0.0);
  if (f64x2.extract_lane(sg1, 1) == 0.0 && f64x2.extract_lane(sg2, 1) == 0.0 && f64x2.extract_lane(sg3, 1) == 0.0 && f64x2.extract_lane(sg4, 1) == 0.0) wr(bb, 0.0);
}

// ノイズ波形のオペレータを持つボイスは SIMD にせず、1 ボイスずつ計算する (乱数を共有する順序があるため)
function hasNoise(v: i32): bool {
  return rd(opAt(v, 0) + 12) != 0.0 || rd(opAt(v, 1) + 12) != 0.0 || rd(opAt(v, 2) + 12) != 0.0 || rd(opAt(v, 3) + 12) != 0.0;
}

// renderScalar の SIMD 版。鳴っているボイスを番号順に 2 つずつ組にする (足し込みの順序は変わらない)。
// pend は「組の相手を待っているボイス」(なければ -1)。ノイズ波形のボイスが来たら、待っているボイスを先に 1 つだけで計算してから、
// そのボイスを計算する (番号順を崩さないため)
export function renderSimd(s: i32, e: i32): void {
  let pend = -1;
  for (let v = 0; v < ${NUM_VOICES}; v++) {
    if (rd(v * VS) == 0.0) continue;
    if (hasNoise(v)) {
      if (pend >= 0) { render(pend, s, e); pend = -1; }
      render(v, s, e);
    } else if (pend < 0) {
      pend = v;
    } else {
      render2(pend, v, s, e);
      pend = -1;
    }
  }
  if (pend >= 0) render(pend, s, e);
}

// テスト・ベンチ用: clearOut + renderSimd (アプリは clearOut と renderSimd を別々に呼ぶ)
export function processBlockSimd(n: i32): void {
  clearOut(n);
  renderSimd(0, n);
}
`;

// ---------------------------------------------------------------------------------------------------------------------
// 生成する AssemblyScript のソース全体
// ---------------------------------------------------------------------------------------------------------------------
const build = (withSimd) => `// 自動生成 (gen.mjs)。直接は編集しない。
// 状態の配置は src/Synth/Engine.purs の「状態の配置」と同じ (ボイス 1 つ = 84 個の f64、オペレータ 1 つ = 16 個)。
//
// 状態の配列 st の項目の位置:
//   ボイス単位 (st[v * 84 + 項目])
//     0 active (鳴っているか)  1 note  2 gain  3 panL  4 panR  5 patch  6 alg  7 fbs (フィードバックの強さ)  8 fb1  9 fb2
//     10 lfoPh (LFO の位相)  11 lfoFreq  12 pmd  13 amd  14 pegStart  15 pegTime  16 pegT (発音からの経過秒)
//   オペレータ単位 (st[v * 84 + 20 + k * 16 + 項目]。k は 0〜3)
//     0 phase  1 inc  2 env  3 stage  4 arK  5 drD  6 srD  7 rrD  8 slDb  9 tlDb  10 am  11 tab  12 noise  13 nph  14 nv
//   段階 (stage): 0 止まっている  1 アタック  2 ディケイ  3 サステイン  4 リリース
//
// 呼び出す側 (Synth/Worklet.js・Synth/Engine.js・tools/test_wasm.mjs・bench/wasm/bench.mjs) が使うもの:
//   ST EXP ROUT TAB OUTL OUTR SEED         メモリの配置 (バイト位置。下の表)。JS 側がそこへ表や状態の窓 (Float64Array など) を作る
//   init(sr)                                サンプルレートを設定する
//   clearOut(n)                             出力の先頭 n サンプルを 0 に戻す
//   renderScalar(s, e)${withSimd ? ' / renderSimd(s, e)' : ''}   区間 [s, e) を描いて出力に足す (アプリが使う)
//   processBlock(n)${withSimd ? ' / processBlockSimd(n)' : ''}   clearOut + render (テスト・ベンチ用)
//   activeVoices()                          鳴っているボイスの数 (テスト・ベンチ用)
//   memory                                  WebAssembly のメモリ
//
// メモリの配置 (バイト位置)。このモジュールは静的データもヒープ (new) も使わないので、メモリは JS が置く表・状態と出力バッファだけで使われる。
// 先頭の 64 KiB を空けてあるのは、AssemblyScript が将来静的データを置いても重ならないようにする余裕 (今は何も置いていない)。
//   ST    全ボイスの状態。f64 が 264 × 84 個。Engine.purs の st と同じもので、JS 側 (発音・消音・音色の反映) もここを直接読み書きする
//   EXP   減衰 (dB) → 振幅の表。f64 が 6146 個 (0〜96 dB を 1/64 dB 刻み)
//   ROUT  アルゴリズムの係数。f64 が 8 × 16 個
//   TAB   波形表。f32 が 5 波形 × 4097 個 (単精度にしてメモリを小さくしてある。JS 版の Wave と同じ)
//   OUTL / OUTR  出力 (左・右)。f32 が 4096 個ずつ (1 ブロックに描ける上限)
//   SEED  ノイズの乱数の状態 (xorshift32)。i32 が 1 個
// 表 (EXP / ROUT / TAB) の中身は、起動時に JS が Engine.purs の値を写す (Engine.purs の wasmSetup)。長さが合っているかは tools/test_wasm.mjs が確かめる。

export const ST: i32 = 65536;                       // f64[264 * 84]  全ボイスの状態
export const EXP: i32 = ST + ${NUM_VOICES} * ${VOICE_STRIDE} * 8;          // f64[${EXP_N}]      減衰 (dB) → 振幅の表
export const ROUT: i32 = EXP + ${EXP_N} * 8;            // f64[${ROUT_N}]       アルゴリズムの係数
export const TAB: i32 = ROUT + ${ROUT_N} * 8;             // f32[${TAB_N}]  波形表
export const OUTL: i32 = (TAB + ${TAB_N} * 4 + 15) & ~15; // f32[${OUT_CAP}]  出力の左 (最大 ${OUT_CAP} サンプル)
export const OUTR: i32 = OUTL + ${OUT_CAP * 4};                    // f32[${OUT_CAP}]  出力の右
export const SEED: i32 = OUTR + ${OUT_CAP * 4};                // i32            ノイズの乱数 (xorshift32)

// 1 ボイスあたりの f64 の数 (Engine.purs の voiceStride)
const VS: i32 = ${VOICE_STRIDE};
// サンプルレート (Hz)。init で設定する (音色から位相の増分などを計算するのは JS 側。ここでは区間の長さを秒にするためだけに使う)
let SR: f64 = 44100.0;
export function init(sr: f64): void { SR = sr; }

// 状態の配列 (ST から始まる f64 の並び) の i 番目を読む / 書く。i は f64 の番号 (バイト位置ではない)
@inline function rd(i: i32): f64 { return load<f64>(ST + (i << 3)); }
@inline function wr(i: i32, x: f64): void { store<f64>(ST + (i << 3), x); }
// ボイス v のオペレータ k (0〜3) の先頭の番号 (Engine.purs の opAt)。ボイス単位の項目が 20 個あり、そのあとに 16 個ずつ
@inline function opAt(v: i32, k: i32): i32 { return v * VS + 20 + k * 16; }

// ノイズ波形の乱数 (Engine.purs の rnd)。xorshift32 で、[-1, 1) の値を返す。
// 状態 (SEED) は全ボイスで共有する。符号付き 32 ビット整数のまま計算するので、JS 版 (Int のビット演算) と同じ並びになる
function rnd(): f64 {
  let s = load<i32>(SEED);
  s ^= s << 13;
  s ^= s >>> 17;
  s ^= s << 5;
  store<i32>(SEED, s);
  return <f64>s / 2147483648.0;
}

// エンベロープの段階ごとの係数 (Engine.purs の stageAdd / stageMul / stageLim / nextStage)。
// 1 サンプルで減衰量 e を  e + add - (e + 1) * mul  にし、アタックは lim 以下、それ以外は lim 以上になったら次の段階へ移る
//   add: ディケイは DR、サステインは SR、リリースは RR の 1 サンプルの減衰 (dB)。アタックと止まっているときは 0
//   (mul は、アタックのときだけアタックの係数 ar で、他は 0。式が短いので、呼ぶ側 (g1 == 1.0 ? ar : 0.0) に展開してある)
//   lim: 次の段階へ移る境目。アタックは 0 dB、ディケイは SL、止まっているときは無限大 (移らない)、サステイン・リリースは 96 dB (無音)
@inline function nextStage(sg: f64): f64 { return sg == 1.0 ? 2.0 : sg == 2.0 ? 3.0 : 0.0; }
@inline function stageAdd(sg: f64, dr: f64, sr: f64, rr: f64): f64 {
  return sg == 2.0 ? dr : sg == 3.0 ? sr : sg == 4.0 ? rr : 0.0;
}
@inline function stageLim(sg: f64, sl: f64): f64 {
  return sg == 1.0 ? 0.0 : sg == 2.0 ? sl : sg == 0.0 ? f64.POSITIVE_INFINITY : 96.0;
}

// 波形表 0 番 (サイン波) を、位相 p (単位: 周期) で線形補間して読む (LFO 用。Engine.purs の lfoSine = readTab 0)。
// op の中の表の読み出しと同じ計算で、表の開始位置が 0 のもの
function lfoSine(p: f64): f64 {
  const x = (p - floor<f64>(p)) * 4096.0;
  const i = <i32>x;
  const a = <f64>load<f32>(TAB + (i << 2));
  return a + (<f64>load<f32>(TAB + (i << 2), 4) - a) * (x - <f64>i);
}

// LFO とピッチエンベロープを dt 秒 (= 区間の長さ) 進めて、この区間のピッチ倍率 PM と AM の深さ AMATT (dB) を求める
// (Engine.purs の lfoStep / pegStep と、render の pm / amAtt の計算)。サンプルごとではなく、区間に 1 回だけ計算する。
// AssemblyScript は 2 つの値を割り当てなしには返せないので、結果は 2 つのグローバル変数に置く。
//   LFO:  位相を freq × dt 進め、l = サイン (-1〜1)。ピッチは 2^(l × pmd / 1200) 倍 (pmd はセント)、AM は (1 - l) × 0.5 × amd dB
//   ピッチエンベロープ: 発音から t 秒後に、開始値 (半音) が exp(-t / tc) で 0 へ戻る。ピッチは 2^(その半音 / 12) 倍。tc は pegTime
let PM: f64 = 1.0;
let AMATT: f64 = 0.0;
function prep(v: i32, dt: f64): void {
  const b = v * VS;
  const lfoFreq = rd(b + 11);
  const pmd = rd(b + 12);
  const amd = rd(b + 13);
  const lfoOn: bool = lfoFreq > 0.0 && (pmd > 0.0 || amd > 0.0);
  let l = 0.0;
  if (lfoOn) {
    const ph = rd(b + 10) + lfoFreq * dt;
    wr(b + 10, ph - floor<f64>(ph));
    l = lfoSine(ph);
  }
  let peg = 1.0;
  const pegStart = rd(b + 14);
  if (pegStart != 0.0) {
    const t = rd(b + 16);
    const tc = rd(b + 15);
    wr(b + 16, t + dt);
    peg = Math.pow(2.0, pegStart * Math.exp(-t / tc) / 12.0);
  }
  PM = (lfoOn ? Math.pow(2.0, l * pmd / 1200.0) : 1.0) * peg;
  AMATT = lfoOn ? (1.0 - l) * 0.5 * amd : 0.0;
}

// ボイス v のサンプル s〜e-1 を出力に足す (Engine.purs の render)。流れ:
//   ① prep で LFO・ピッチエンベロープを進める → ② 4 つのオペレータの値と状態をローカル変数へ読む (load)
//   → ③ アルゴリズムの係数・音量を読む → ④ サンプルごとに OP1 → OP4 の順に計算して出力へ足す → ⑤ 状態を書き戻す (save)
//   全オペレータが止まったら、ボイスを空ける (active を 0 にして、以降の区間では計算しない)
function render(v: i32, s: i32, e: i32): void {
  const b = v * VS;
  const dt = <f64>(e - s) / SR;
  prep(v, dt);
  const pm = PM;
  const amAtt = AMATT;
${[1, 2, 3, 4].map(load).join('')}
  // アルゴリズムの係数 (ROUT の 1 アルゴリズム = f64 が 16 個): 3〜11 番は「OP2〜4 が OP1〜3 から受ける変調」の有無、12〜15 番は出力に足すか。
  // 変調はフルスケールで ±2 周期 (modIndex = 2.0)。m の添字は「変調を受けるオペレータ」「与えるオペレータ」。
  // fbs は OP1 のフィードバックの強さ、gL / gR は左右の音量 (パン × ボイスの音量 × 基準レベル 0.3)
  const alg = <i32>rd(b + 6);
  const fbs = rd(b + 7) * 0.5;
  const gain = rd(b + 2) * 0.3;
  const gL = rd(b + 3) * gain;
  const gR = rd(b + 4) * gain;
  const r = ROUT + ((alg * 16) << 3);
  const m21 = load<f64>(r, 3 * 8) * 2.0;
  const m31 = load<f64>(r, 6 * 8) * 2.0;
  const m32 = load<f64>(r, 7 * 8) * 2.0;
  const m41 = load<f64>(r, 9 * 8) * 2.0;
  const m42 = load<f64>(r, 10 * 8) * 2.0;
  const m43 = load<f64>(r, 11 * 8) * 2.0;
  const w1 = load<f64>(r, 12 * 8);
  const w2 = load<f64>(r, 13 * 8);
  const w3 = load<f64>(r, 14 * 8);
  const w4 = load<f64>(r, 15 * 8);
  let fb1 = rd(b + 8);
  let fb2 = rd(b + 9);
  // サンプルループ。OP1 の変調入力は、自分の直前 2 サンプルの出力の平均にフィードバックの強さを掛けたもの (fbs に 0.5 を含めてある)。
  // OP2〜4 は、前のオペレータの出力 (c1〜c3) に係数を掛けて足したもの
  for (let i = s; i < e; i++) {
${op(1, '(fb1 + fb2) * fbs')}
    const c1 = y1;
    fb2 = fb1;
    fb1 = c1;
${op(2, 'm21 * c1')}
    const c2 = y2;
${op(3, 'm31 * c1 + m32 * c2')}
    const c3 = y3;
${op(4, 'm41 * c1 + m42 * c2 + m43 * c3')}
    const c4 = y4;
    // 出力: キャリア (w = 1 のオペレータ) を足して左右の音量を掛け、出力バッファ (単精度) へ足す。足すたびに f32 に丸められる
    const out = w1 * c1 + w2 * c2 + w3 * c3 + w4 * c4;
    const pl = OUTL + (i << 2);
    const pr = OUTR + (i << 2);
    store<f32>(pl, <f32>(<f64>load<f32>(pl) + out * gL));
    store<f32>(pr, <f32>(<f64>load<f32>(pr) + out * gR));
  }
  // 状態の書き戻し (ad / mu / li は段階から作り直せるので書かない)
${[1, 2, 3, 4].map(save).join('')}
  wr(b + 8, fb1);
  wr(b + 9, fb2);
  if (sg1 == 0.0 && sg2 == 0.0 && sg3 == 0.0 && sg4 == 0.0) wr(b, 0.0);
}

// 出力バッファの先頭 n サンプルを 0 に戻す (ブロックの始めに呼ぶ)
export function clearOut(n: i32): void {
  memory.fill(OUTL, 0, n << 2);
  memory.fill(OUTR, 0, n << 2);
}

// 区間 [s, e) を描いて出力に足す。鳴っているボイス (active != 0) だけ計算する (Engine.purs の process の内側のループ)。
// 発音・消音の予約の時刻でブロックを区切るため、1 ブロックのうちに区間を変えて何回も呼ばれる
export function renderScalar(s: i32, e: i32): void {
  for (let v = 0; v < ${NUM_VOICES}; v++) {
    if (rd(v * VS) != 0.0) render(v, s, e);
  }
}

// テスト・ベンチ用: clearOut + renderScalar (アプリは clearOut と renderScalar / renderSimd を別々に呼ぶ)
export function processBlock(n: i32): void {
  clearOut(n);
  renderScalar(0, n);
}

${withSimd ? simd : ''}
// 鳴っているボイスの数 (テスト・ベンチ用)
export function activeVoices(): i32 {
  let c = 0;
  for (let v = 0; v < ${NUM_VOICES}; v++) if (rd(v * VS) != 0.0) c++;
  return c;
}
`;

// SIMD 付き (engine.ts) と、SIMD なし (engine-scalar.ts。SIMD に対応していない古いブラウザ用) の 2 つを作る
for (const [name, withSimd] of [['engine.ts', true], ['engine-scalar.ts', false]]) {
  const src = build(withSimd);
  writeFileSync(new URL('./assembly/' + name, import.meta.url), src);
  console.log('generated', name, src.length, 'bytes');
}
