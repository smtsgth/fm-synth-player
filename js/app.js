/*
 * app.js — 画面、オーディオグラフ、MML シーケンサ、音色エディタ、鍵盤
 */
(() => {
  'use strict';

  const $ = (sel) => document.querySelector(sel);
  const STORAGE_KEY = 'fme.bank.v3';
  const OLD_STORAGE_KEY = 'fme.bank.v2';  // 拡張音色を入れる前の形式 (メロディ 128 + ドラム 12)
  const SEQ_VOICES = 136;         // ボイス 0〜111 はメロディのトラック (和音を含む)、112〜135 はリズムトラック R
  const KEY_VOICE_START = 136;    // ボイス 136〜151 は鍵盤・ドラムパッド演奏用
  const NUM_VOICES = 152;
  const BANK_SIZE = PRESET_BANK.length; // メロディ 128 + 拡張 32 + ドラム 18
  const NOTE_NAMES = ['C', 'C#', 'D', 'D#', 'E', 'F', 'F#', 'G', 'G#', 'A', 'A#', 'B'];
  const noteName = (n) => NOTE_NAMES[n % 12] + (Math.floor(n / 12) - 1);
  const clamp = (v, lo, hi) => Math.min(hi, Math.max(lo, v));
  const trackColor = (name) => {
    if (name === 'R') return '#f687b3';
    const n = (name.charCodeAt(0) - 65) + 26 * (parseInt(name.slice(1), 10) || 0);
    return `hsl(${(n * 47 + 175) % 360} 70% ${n % 16 < 8 ? 62 : 52}%)`;
  };
  const KBD_COLOR = '#f6ad55';
  const isDrum = (id) => id >= DRUM_FIRST;
  const DRUM_JA = ['バスドラム', 'スネア', 'クローズHH', 'オープンHH', 'クラッシュ', 'ライド', 'ハイタム', 'ミッドタム', 'ロータム', 'クラップ', 'リム', 'カウベル',
    'フロアタム', 'ハイコンガ', 'ローコンガ', 'タンバリン', 'シェイカー', 'クラベス'];

  const OP_PARAMS = [
    { key: 'ar', label: 'AR', min: 0, max: 31, tip: 'アタックレート (大きいほど速い。0 で発音しない)' },
    { key: 'dr', label: 'DR', min: 0, max: 31, tip: 'ディケイレート (SL まで減衰する速さ)' },
    { key: 'sl', label: 'SL', min: 0, max: 15, tip: 'サスティンレベル (1 段 3 dB の減衰)' },
    { key: 'sr', label: 'SR', min: 0, max: 31, tip: 'サスティンレート (SL 到達後の減衰。0 で保持)' },
    { key: 'rr', label: 'RR', min: 0, max: 15, tip: 'リリースレート (キーオフ後の減衰)' },
    { key: 'tl', label: 'TL', min: 0, max: 127, tip: 'トータルレベル (出力の減衰、1 段 0.75 dB)' },
    { key: 'ks', label: 'KS', min: 0, max: 3, tip: 'キースケール (高音ほどエンベロープを速く)' },
    { key: 'mul', label: 'MUL', min: 0, max: 15, tip: '周波数倍率 (0 = 0.5 倍)。ノイズ波形では明るさ' },
    { key: 'dt', label: 'DT', min: -7, max: 7, tip: 'デチューン (1 段 2.5 セント)' },
  ];
  const GLOBAL_PARAMS = [
    { key: 'fb', label: 'FB', min: 0, max: 7, step: 1, tip: 'OP1 のセルフフィードバック量' },
    { key: 'lfo.freq', label: 'LFO 速度', min: 0, max: 20, step: 0.1, unit: 'Hz', tip: 'LFO の周波数' },
    { key: 'lfo.pmd', label: 'ビブラート', min: 0, max: 100, step: 1, unit: 'cent', tip: 'LFO による音程の揺れ幅' },
    { key: 'lfo.amd', label: 'トレモロ', min: 0, max: 24, step: 0.5, unit: 'dB', tip: 'LFO による音量の揺れ幅 (AM をオンにした OP に掛かる)' },
    { key: 'pitch.start', label: 'ピッチEG', min: -48, max: 48, step: 1, unit: '半音', tip: '発音直後の音程のずれ (ドラムのピッチ下降など)' },
    { key: 'pitch.time', label: 'EG 時間', min: 0.005, max: 1, step: 0.005, unit: '秒', tip: 'ピッチのずれが約 1/3 に戻るまでの時間' },
    { key: 'note', label: '発音ノート', min: 0, max: 127, step: 1, unit: '', tip: 'リズムトラックで鳴らすときの音程', drum: true, fmt: (v) => `${v} ${noteName(v)}` },
    { key: 'pan', label: 'パン', min: 0, max: 127, step: 1, unit: '', tip: 'リズムトラックで鳴らすときの定位 (64 が中央)', drum: true },
  ];
  const CARRIERS = [[3], [3], [3], [3], [1, 3], [1, 2, 3], [1, 2, 3], [0, 1, 2, 3]];
  const ALG_LAYOUT = [
    { pos: [[0, 0], [1, 0], [2, 0], [3, 0]], edges: [[0, 1], [1, 2], [2, 3]] },
    { pos: [[0, 0], [0, 1], [1, 0.5], [2, 0.5]], edges: [[0, 2], [1, 2], [2, 3]] },
    { pos: [[1, 0], [0, 1], [1, 1], [2, 0.5]], edges: [[1, 2], [0, 3], [2, 3]] },
    { pos: [[0, 0], [1, 0], [1, 1], [2, 0.5]], edges: [[0, 1], [1, 3], [2, 3]] },
    { pos: [[0, 0], [1, 0], [0, 1], [1, 1]], edges: [[0, 1], [2, 3]] },
    { pos: [[0, 1], [1, 0], [1, 1], [1, 2]], edges: [[0, 1], [0, 2], [0, 3]] },
    { pos: [[0, 0], [1, 0], [1, 1], [1, 2]], edges: [[0, 1]] },
    { pos: [[0, 0], [0, 1], [0, 2], [0, 3]], edges: [] },
  ];

  const getPath = (o, path) => path.split('.').reduce((a, k) => (a == null ? a : a[k]), o);
  const setPath = (o, path, v) => {
    const ks = path.split('.');
    const last = ks.pop();
    ks.reduce((a, k) => a[k], o)[last] = v;
  };

  // ------------------------------------------------------------------ 音色データ
  // 外から来た音色データを範囲内に収める (id は既定値を取るプリセットの番号)
  function sanitizePatch(p, id) {
    p = p || {};
    const base = PRESET_BANK[id] || PRESET_BANK[0];
    const lfo = p.lfo || {};
    const pitch = p.pitch || {};
    const num = (v, lo, hi, def) => (v != null && v !== '' && Number.isFinite(+v) ? clamp(+v, lo, hi) : def);
    const out = {
      name: String(p.name || base.name || 'Patch').slice(0, 24),
      alg: num(p.alg, 0, 7, base.alg) | 0,
      fb: num(p.fb, 0, 7, base.fb) | 0,
      lfo: { freq: num(lfo.freq, 0, 20, 5), pmd: num(lfo.pmd, 0, 100, 0), amd: num(lfo.amd, 0, 24, 0) },
      pitch: { start: num(pitch.start, -48, 48, 0) | 0, time: num(pitch.time, 0.005, 1, 0.05) },
      ops: [],
    };
    for (let i = 0; i < 4; i++) {
      const src = (p.ops && p.ops[i]) || {};
      const b = base.ops[i];
      const o = {};
      for (const d of OP_PARAMS) o[d.key] = Math.round(num(src[d.key], d.min, d.max, b[d.key]));
      o.am = src.am == null ? !!b.am : !!src.am;
      o.wave = Math.round(num(src.wave, 0, WAVE_NAMES.length - 1, b.wave || 0));
      out.ops.push(o);
    }
    if (isDrum(id)) {
      out.note = Math.round(num(p.note, 0, 127, base.note));
      out.pan = Math.round(num(p.pan, 0, 127, base.pan));
    }
    if (base.gm != null) out.gm = base.gm;
    return out;
  }
  const presetBank = () => PRESET_BANK.map((p, i) => sanitizePatch(p, i));

  // 配列 (旧形式・メロディのみでも可) をバンクに読み込む。足りない分はプリセットで埋める
  function bankFrom(arr) {
    return PRESET_BANK.map((p, i) => sanitizePatch(arr[i] || p, i));
  }

  // 旧形式 (0〜127 メロディ、128〜139 ドラム) を今の並びに直す
  function migrateOld(arr) {
    const out = [];
    for (let i = 0; i < 128; i++) out[i] = arr[i];
    for (let k = 0; k < 12; k++) out[DRUM_FIRST + k] = arr[128 + k];
    return out;
  }
  function loadBank() {
    try {
      const s = localStorage.getItem(STORAGE_KEY);
      if (s) {
        const arr = JSON.parse(s);
        if (Array.isArray(arr) && arr.length) return bankFrom(arr);
      }
      const old = localStorage.getItem(OLD_STORAGE_KEY);
      if (old) {
        const arr = JSON.parse(old);
        if (Array.isArray(arr) && arr.length) return bankFrom(migrateOld(arr));
      }
    } catch (e) { /* 壊れたデータは無視してプリセットに戻す */ }
    return presetBank();
  }
  let saveTimer = 0;
  function saveBank() {
    clearTimeout(saveTimer);
    saveTimer = setTimeout(() => {
      try { localStorage.setItem(STORAGE_KEY, JSON.stringify(bank)); } catch (e) { /* 保存できない環境では無視 */ }
    }, 300);
  }

  let bank = loadBank();
  let curPatch = 0;
  let clipboard = null;

  // ------------------------------------------------------------------ オーディオ
  const engine = { ctx: null, node: null, master: null, analyser: null, ready: null };
  let workletUrl = null;

  function getWorkletUrl() {
    if (!workletUrl) {
      const src = `(${FMProcessorModule.toString()})();`;
      workletUrl = URL.createObjectURL(new Blob([src], { type: 'text/javascript' }));
    }
    return workletUrl;
  }

  async function buildGraph(ctx, processorOptions) {
    await ctx.audioWorklet.addModule(getWorkletUrl());
    const node = new AudioWorkletNode(ctx, 'fm-synth', {
      numberOfInputs: 0, numberOfOutputs: 1, outputChannelCount: [2], processorOptions,
    });
    const master = ctx.createGain();
    master.gain.value = masterGain();
    const comp = ctx.createDynamicsCompressor();
    comp.threshold.value = -10;
    comp.knee.value = 8;
    comp.ratio.value = 4;
    comp.attack.value = 0.003;
    comp.release.value = 0.15;
    node.connect(master);
    master.connect(comp);
    return { node, master, out: comp };
  }

  function ensureAudio() {
    if (engine.ctx) {
      if (engine.ctx.state === 'suspended') engine.ctx.resume();
      return engine.ready;
    }
    const ctx = new AudioContext({ latencyHint: 'interactive' });
    engine.ctx = ctx;
    ctx.onstatechange = updateAudioBadge;
    engine.ready = (async () => {
      const g = await buildGraph(ctx, { patches: bank });
      const analyser = ctx.createAnalyser();
      analyser.fftSize = 2048;
      g.out.connect(analyser);
      analyser.connect(ctx.destination);
      Object.assign(engine, { node: g.node, master: g.master, analyser });
      updateAudioBadge();
    })().catch((e) => {
      showErrors([`オーディオの初期化に失敗しました: ${e.message}`]);
      throw e;
    });
    return engine.ready;
  }

  const post = (msg) => { if (engine.node) engine.node.port.postMessage(msg); };
  const masterGain = () => Math.pow(+$('#masterVol').value / 100, 2) * 1.4;

  function updateAudioBadge() {
    const b = $('#audioState');
    const st = engine.ctx ? engine.ctx.state : 'none';
    b.textContent = st === 'running' ? `音声: 動作中 ${engine.ctx.sampleRate} Hz` : st === 'suspended' ? '音声: 一時停止' : '音声: 未開始 (クリックで開始)';
    b.classList.toggle('on', st === 'running');
  }

  // MML のイベントをワークレットへ送る形にする (ドラムは音色・音程・定位をドラム音色から取る)
  function toEngineEvent(ev, t) {
    if (ev.type === 'off') return { t, type: 'off', v: ev.v };
    if (ev.drum != null) {
      const id = DRUM_FIRST + ev.drum;
      const p = bank[id];
      return { t, type: 'on', v: ev.v, note: p.note, gain: ev.gain, pan: p.pan, patch: id };
    }
    return { t, type: 'on', v: ev.v, note: ev.note, gain: ev.gain, pan: ev.pan, patch: bank[ev.patch] ? ev.patch : 0 };
  }

  // ------------------------------------------------------------------ MML プレイヤー
  const player = {
    song: null, playing: false, startTime: 0, cursor: 0, loopOffset: 0, timer: 0,
    uiQueue: [], trackState: new Map(),
  };

  function showErrors(list) {
    const el = $('#mmlErrors');
    if (!list.length) { el.hidden = true; el.textContent = ''; return; }
    el.hidden = false;
    el.textContent = list.join('\n');
  }

  function compileSong() {
    const song = MML.compile($('#mml').value);
    const missing = new Set();
    for (const e of song.events) if (e.type === 'on' && e.drum == null && !bank[e.patch]) missing.add(e.patch);
    for (const m of missing) song.errors.push(`音色 @${m} は存在しないため @0 で鳴らします (@0〜@${BANK_SIZE - 1})`);
    return song;
  }

  // fromSec: 曲の途中 (秒) から再生する。ループすると先頭に戻る
  async function play(fromSec = 0) {
    if (typeof fromSec !== 'number' || !(fromSec > 0)) fromSec = 0;
    const song = compileSong();
    showErrors(song.errors);
    if (!song.events.length) {
      showErrors([...song.errors, '演奏する音符がありません']);
      return;
    }
    await ensureAudio();
    stop();
    if (fromSec >= song.duration) fromSec = 0;
    player.song = song;
    player.startTime = engine.ctx.currentTime + 0.12 - fromSec;
    player.cursor = 0;
    while (player.cursor < song.events.length && song.events[player.cursor].time < fromSec - 1e-9) player.cursor++;
    player.loopOffset = 0;
    player.playing = true;
    buildTrackMonitor(song);
    schedule();
    player.timer = setInterval(schedule, 25);
    $('#btnPlay').classList.add('active');
  }

  function stop() {
    clearInterval(player.timer);
    player.timer = 0;
    if (player.playing) post({ type: 'stop', voices: [...Array(SEQ_VOICES).keys()] });
    player.playing = false;
    player.uiQueue = [];
    for (const st of player.trackState.values()) { st.label = null; st.midi = null; st.notes.clear(); }
    $('#btnPlay').classList.remove('active');
  }

  // 先読みしてワークレットへ時刻指定のイベントを送る
  function schedule() {
    const { song } = player;
    const ctx = engine.ctx;
    if (!player.playing || !ctx) return;
    const sr = ctx.sampleRate;
    const horizon = ctx.currentTime + (document.hidden ? 1.5 : 0.3); // 背景タブではタイマーが間引かれるので多めに
    const loop = $('#chkLoop').checked;
    const batch = [];
    for (;;) {
      if (player.cursor >= song.events.length) {
        if (loop && song.duration > 0) { player.loopOffset += song.duration; player.cursor = 0; continue; }
        break;
      }
      const ev = song.events[player.cursor];
      const t = player.startTime + player.loopOffset + ev.time;
      if (t > horizon) break;
      batch.push(toEngineEvent(ev, Math.round(t * sr)));
      player.uiQueue.push({ time: t, ev });
      player.cursor++;
    }
    if (batch.length) post({ type: 'events', events: batch });
    if (!loop && player.cursor >= song.events.length && ctx.currentTime > player.startTime + player.loopOffset + song.duration + 0.3) {
      stop();
    }
  }

  function buildTrackMonitor(song) {
    const box = $('#tracks');
    box.innerHTML = '';
    player.trackState = new Map();
    for (const t of song.tracks) {
      const row = document.createElement('div');
      row.className = 'trow';
      row.innerHTML = `<span class="tname" style="background:${trackColor(t.name)}">${t.name}</span>` +
        '<span class="ticon"></span><span class="tpatch"></span><span class="tnote mono">-</span><span class="tmeter"><i></i></span>';
      box.appendChild(row);
      player.trackState.set(t.name, {
        label: null, midi: null, notes: new Map(), level: 0, patch: null, row, color: trackColor(t.name), rhythm: t.rhythm,
        elPatch: row.querySelector('.tpatch'), elIcon: row.querySelector('.ticon'), iconKey: null, elNote: row.querySelector('.tnote'), elMeter: row.querySelector('.tmeter i'),
      });
    }
  }

  function updatePlayerUI(now) {
    // 鳴った時刻を過ぎたイベントを画面に反映
    const q = player.uiQueue;
    let k = 0;
    while (k < q.length && q[k].time <= now) {
      const { ev } = q[k];
      const st = player.trackState.get(ev.track);
      if (st) {
        if (ev.type === 'on') {
          st.level = ev.gain;
          if (ev.drum != null) { st.label = MML.DRUMS[ev.drum]; st.patch = DRUM_FIRST + ev.drum; }
          else { st.notes.set(ev.v, ev.note); st.patch = ev.patch; }
        } else if (ev.drum == null && st.notes.get(ev.v) === ev.note) {
          st.notes.delete(ev.v);
        }
        if (ev.drum == null) {
          const ns = [...st.notes.values()].sort((a, b) => a - b);
          st.midi = ns.length ? ns[0] : null;
          st.label = ns.length ? noteName(ns[0]) + (ns.length > 1 ? `+${ns.length - 1}` : '') : null;
        }
      }
      k++;
    }
    if (k) q.splice(0, k);

    for (const st of player.trackState.values()) {
      if (st.rhythm || st.midi == null) st.level *= st.rhythm ? 0.85 : 0.9;
      const p = bank[st.patch];
      const ptext = st.patch == null ? '' : isDrum(st.patch) ? `ドラム ${p ? p.name : ''}` : `@${st.patch} ${p ? p.name : '?'}`;
      if (st.elPatch.textContent !== ptext) st.elPatch.textContent = ptext;
      const ikey = st.patch == null ? null : FMIcons.keyOf(st.patch);
      if (ikey !== st.iconKey) { st.iconKey = ikey; st.elIcon.innerHTML = ikey ? FMIcons.svg(ikey, 16) : ''; }
      const ntext = st.label == null || (st.rhythm && st.level < 0.05) ? '-' : st.label;
      if (st.elNote.textContent !== ntext) st.elNote.textContent = ntext;
      st.elMeter.style.width = `${Math.round(clamp(st.level, 0, 1) * 100)}%`;
    }

    const pos = $('#position');
    const song = player.song;
    if (song) {
      let el = player.playing ? Math.max(0, now - player.startTime) : 0;
      if ($('#chkLoop').checked && song.duration > 0) el %= song.duration;
      el = Math.min(el, song.duration);
      pos.textContent = `${fmtTime(el)} / ${fmtTime(song.duration)}`;
    }
  }
  const fmtTime = (t) => `${Math.floor(t / 60)}:${(t % 60).toFixed(1).padStart(4, '0')}`;

  // ------------------------------------------------------------------ WAV 書き出し
  async function exportWav() {
    const song = compileSong();
    showErrors(song.errors);
    if (!song.events.length) { showErrors([...song.errors, '演奏する音符がありません']); return; }
    const btn = $('#btnWav');
    btn.disabled = true;
    btn.textContent = '書き出し中…';
    try {
      const sr = 44100;
      const len = Math.ceil((song.duration + 2) * sr);
      const off = new OfflineAudioContext(2, len, sr);
      const events = song.events.map((e) => toEngineEvent(e, Math.round(e.time * sr)));
      const g = await buildGraph(off, { patches: bank, events });
      g.out.connect(off.destination);
      const buf = await off.startRendering();
      const blob = encodeWav(buf);
      const a = document.createElement('a');
      a.href = URL.createObjectURL(blob);
      const sel = $('#songSelect');
      const base = (sel.selectedOptions[0] ? sel.selectedOptions[0].text : 'song').replace(/[\\/:*?"<>|「」]/g, '').trim();
      a.download = `${base || 'fm-song'}.wav`;
      document.body.appendChild(a);
      a.click();
      a.remove();
      setTimeout(() => URL.revokeObjectURL(a.href), 5000);
    } catch (e) {
      showErrors([`WAV 書き出しに失敗しました: ${e.message}`]);
    } finally {
      btn.disabled = false;
      btn.textContent = 'WAV 書き出し';
    }
  }

  function encodeWav(buf) {
    const ch = buf.numberOfChannels, n = buf.length, sr = buf.sampleRate;
    const data = new DataView(new ArrayBuffer(44 + n * ch * 2));
    const str = (o, s) => { for (let i = 0; i < s.length; i++) data.setUint8(o + i, s.charCodeAt(i)); };
    str(0, 'RIFF'); data.setUint32(4, 36 + n * ch * 2, true); str(8, 'WAVE');
    str(12, 'fmt '); data.setUint32(16, 16, true); data.setUint16(20, 1, true); data.setUint16(22, ch, true);
    data.setUint32(24, sr, true); data.setUint32(28, sr * ch * 2, true); data.setUint16(32, ch * 2, true); data.setUint16(34, 16, true);
    str(36, 'data'); data.setUint32(40, n * ch * 2, true);
    const chans = [];
    for (let c = 0; c < ch; c++) chans.push(buf.getChannelData(c));
    let o = 44;
    for (let i = 0; i < n; i++) {
      for (let c = 0; c < ch; c++) {
        const v = clamp(chans[c][i], -1, 1);
        data.setInt16(o, v < 0 ? v * 0x8000 : v * 0x7fff, true);
        o += 2;
      }
    }
    return new Blob([data], { type: 'audio/wav' });
  }

  // ------------------------------------------------------------------ 音色エディタ
  const updaters = [];

  function paramRow(def, get, set) {
    const row = document.createElement('label');
    row.className = 'prow';
    row.title = def.tip || '';
    const name = document.createElement('span');
    name.className = 'plabel';
    name.textContent = def.label;
    const range = document.createElement('input');
    range.type = 'range';
    range.min = def.min;
    range.max = def.max;
    range.step = def.step || 1;
    const val = document.createElement('span');
    val.className = 'pval mono';
    const fmt = def.fmt || ((v) => `${v}`);
    range.addEventListener('input', () => {
      set(+range.value);
      val.textContent = fmt(+range.value);
      onPatchEdited();
    });
    // ダブルクリックで数値を直接入力
    val.addEventListener('dblclick', (e) => {
      e.preventDefault();
      const s = prompt(`${def.label} (${def.min}〜${def.max})`, range.value);
      if (s == null || !Number.isFinite(+s)) return;
      range.value = clamp(+s, def.min, def.max);
      range.dispatchEvent(new Event('input'));
    });
    row.append(name, range, val);
    if (def.unit != null) {
      const u = document.createElement('span');
      u.className = 'punit';
      u.textContent = def.unit;
      row.append(u);
    }
    updaters.push(() => {
      const v = get();
      if (def.drum) row.hidden = v == null;
      if (v == null) return;
      range.value = v;
      val.textContent = fmt(v);
    });
    return row;
  }

  function buildEditor() {
    const algSel = $('#alg');
    for (let a = 0; a < 8; a++) algSel.add(new Option(`${a}`, a));
    algSel.addEventListener('change', () => { bank[curPatch].alg = +algSel.value; onPatchEdited(); });
    updaters.push(() => { algSel.value = bank[curPatch].alg; });

    const gp = $('#gparams');
    for (const def of GLOBAL_PARAMS) {
      gp.appendChild(paramRow(def, () => getPath(bank[curPatch], def.key), (v) => setPath(bank[curPatch], def.key, v)));
    }

    const ops = $('#ops');
    for (let i = 0; i < 4; i++) {
      const col = document.createElement('div');
      col.className = 'op';
      col.innerHTML = `<div class="ophead"><span class="opname">OP${i + 1}</span><span class="oprole"></span>` +
        '<label class="check am" title="LFO のトレモロをこの OP に掛ける"><input type="checkbox"> AM</label></div>' +
        '<canvas class="env"></canvas>' +
        '<label class="prow wave" title="オペレータの波形"><span class="plabel">波形</span><select></select></label>';
      const waveSel = col.querySelector('.wave select');
      WAVE_NAMES.forEach((w, k) => waveSel.add(new Option(w, k)));
      waveSel.addEventListener('change', () => { bank[curPatch].ops[i].wave = +waveSel.value; onPatchEdited(); });
      updaters.push(() => { waveSel.value = bank[curPatch].ops[i].wave; });
      for (const def of OP_PARAMS) {
        col.appendChild(paramRow(def, () => bank[curPatch].ops[i][def.key], (v) => { bank[curPatch].ops[i][def.key] = v; }));
      }
      const am = col.querySelector('.am input');
      am.addEventListener('change', () => { bank[curPatch].ops[i].am = am.checked; onPatchEdited(); });
      updaters.push(() => { am.checked = bank[curPatch].ops[i].am; });
      ops.appendChild(col);
    }
  }

  const patchLabel = (i) => (isDrum(i)
    ? `R:${DRUM_KEYS[i - DRUM_FIRST]}  ${bank[i].name}`
    : `@${i}  ${bank[i].name}`);

  function refreshPatchSelect() {
    const sel = $('#patchSelect');
    sel.innerHTML = '';
    PATCH_FAMILIES.forEach((fam, f) => {
      const g = document.createElement('optgroup');
      g.label = `${fam} (@${f * 8}〜@${f * 8 + 7})`;
      for (let i = f * 8; i < f * 8 + 8; i++) g.appendChild(new Option(patchLabel(i), i));
      sel.appendChild(g);
    });
    const g = document.createElement('optgroup');
    g.label = `ドラム (リズムトラック R、@${DRUM_FIRST}〜@${BANK_SIZE - 1})`;
    for (let i = DRUM_FIRST; i < BANK_SIZE; i++) g.appendChild(new Option(patchLabel(i), i));
    sel.appendChild(g);
    sel.value = curPatch;
  }

  function refreshEditor() {
    const p = bank[curPatch];
    $('#patchName').value = p.name;
    $('#patchIcon').innerHTML = FMIcons.svg(curPatch, 22);
    for (const u of updaters) u();
    $('#btnPaste').disabled = !clipboard;
    drawPatchVisuals();
  }

  function onPatchEdited() {
    post({ type: 'patch', id: curPatch, patch: bank[curPatch] });
    saveBank();
    drawPatchVisuals();
  }

  function syncAllPatches() {
    post({ type: 'patches', patches: bank });
    saveBank();
  }

  function selectPatch(i) {
    curPatch = clamp(i, 0, BANK_SIZE - 1);
    $('#patchSelect').value = curPatch;
    refreshEditor();
  }

  function drawPatchVisuals() {
    const p = bank[curPatch];
    drawAlg($('#algSvg'), p.alg, p.fb);
    const car = CARRIERS[p.alg];
    document.querySelectorAll('#ops .op').forEach((col, i) => {
      const isCar = car.includes(i);
      col.classList.toggle('carrier', isCar);
      col.querySelector('.oprole').textContent = isCar ? 'キャリア' : 'モジュレータ';
      drawEnv(col.querySelector('canvas.env'), p.ops[i], isCar);
    });
  }

  function drawAlg(svg, alg, fb) {
    const L = ALG_LAYOUT[alg];
    const car = CARRIERS[alg];
    const BW = 34, BH = 22, CX = 58, CY = 30, PAD = 12, TOP = 20;
    const maxCol = Math.max(...L.pos.map((p) => p[0]));
    const maxRow = Math.max(...L.pos.map((p) => p[1]));
    const busX = PAD + maxCol * CX + BW + 18;
    const W = busX + 46;
    const H = TOP + maxRow * CY + BH + 10;
    const box = (i) => ({ x: PAD + L.pos[i][0] * CX, y: TOP + L.pos[i][1] * CY });
    let s = '<defs><marker id="arr" viewBox="0 0 6 6" refX="5.5" refY="3" markerWidth="6" markerHeight="6" orient="auto">' +
      '<path d="M0,0 L6,3 L0,6 z" class="arrow"/></marker></defs>';
    for (const [a, b] of L.edges) {
      const A = box(a), B = box(b);
      const x1 = A.x + BW, y1 = A.y + BH / 2, x2 = B.x, y2 = B.y + BH / 2;
      const mx = x2 - 9;
      s += Math.abs(y1 - y2) < 0.5
        ? `<path d="M${x1},${y1} H${x2 - 1}" class="wire" marker-end="url(#arr)"/>`
        : `<path d="M${x1},${y1} H${mx} V${y2} H${x2 - 1}" class="wire" marker-end="url(#arr)"/>`;
    }
    const ys = car.map((i) => box(i).y + BH / 2);
    for (const i of car) {
      const B = box(i);
      s += `<path d="M${B.x + BW},${B.y + BH / 2} H${busX}" class="wire out"/>`;
    }
    const midY = (Math.min(...ys) + Math.max(...ys)) / 2;
    s += `<path d="M${busX},${Math.min(...ys)} V${Math.max(...ys)}" class="wire out"/>`;
    s += `<path d="M${busX},${midY} H${busX + 14}" class="wire out" marker-end="url(#arr)"/>`;
    s += `<text x="${busX + 17}" y="${midY + 4}" class="outlabel">OUT</text>`;
    const f = box(0);
    if (fb > 0) {
      s += `<path d="M${f.x + BW - 6},${f.y} V${f.y - 9} H${f.x + 6} V${f.y - 1}" class="wire fb" marker-end="url(#arr)"/>`;
      s += `<text x="${f.x + BW + 2}" y="${f.y - 6}" class="fblabel">FB${fb}</text>`;
    }
    const ops = bank[curPatch].ops;
    for (let i = 0; i < 4; i++) {
      const B = box(i);
      const noise = ops[i].wave === 5;
      s += `<rect x="${B.x}" y="${B.y}" width="${BW}" height="${BH}" rx="4" class="${car.includes(i) ? 'obox car' : 'obox'}${noise ? ' noise' : ''}"/>`;
      s += `<text x="${B.x + BW / 2}" y="${B.y + BH / 2 + 4}" class="olabel">${noise ? `${i + 1}N` : i + 1}</text>`;
    }
    svg.setAttribute('viewBox', `0 0 ${W} ${H}`);
    svg.innerHTML = s;
  }

  // ワークレットと同じ計算でエンベロープの形をプレビューする (横軸 2 秒、1.2 秒でキーオフ)
  function envCurve(o, note = 60) {
    const sr = 2000, onN = 1.2 * sr, total = 2 * sr;
    const ksb = Math.max(0, (note - 36) / 12) * o.ks * 0.5;
    const atk = (r) => (r <= 0 ? Infinity : r >= 31 ? 0 : 8 * Math.pow(2, -(r - 1) / 2));
    const dec = (r) => (r <= 0 ? 0 : 96 / (16 * Math.pow(2, -(Math.min(r, 31) - 1) / 2) * sr));
    const ta = atk(o.ar > 0 ? o.ar + ksb : 0);
    const arK = ta === 0 ? 1 : ta === Infinity ? 0 : Math.min(1, 4.6 / (ta * sr));
    const drD = dec(o.dr > 0 ? o.dr + ksb : 0), srD = dec(o.sr > 0 ? o.sr + ksb : 0), rrD = dec(o.rr * 2 + 1 + ksb);
    const slDb = o.sl >= 15 ? 93 : o.sl * 3;
    let env = 96, stage = 1;
    const out = new Float32Array(total);
    for (let i = 0; i < total; i++) {
      if (i === onN && stage) stage = 4;
      if (stage === 1) { env -= (env + 1) * arK; if (env <= 0) { env = 0; stage = 2; } }
      else if (stage === 2) { env += drD; if (env >= slDb) { env = slDb; stage = 3; } }
      else if (stage === 3) { env += srD; if (env >= 96) { env = 96; stage = 0; } }
      else if (stage === 4) { env += rrD; if (env >= 96) { env = 96; stage = 0; } }
      out[i] = Math.min(96, env + o.tl * 0.75);
    }
    return { out, onN };
  }

  function fitCanvas(cv) {
    const dpr = window.devicePixelRatio || 1;
    const w = Math.max(1, Math.round(cv.clientWidth * dpr)), h = Math.max(1, Math.round(cv.clientHeight * dpr));
    if (cv.width !== w || cv.height !== h) { cv.width = w; cv.height = h; }
    return { w, h, g: cv.getContext('2d') };
  }

  function drawEnv(cv, op, isCar) {
    const { w, h, g } = fitCanvas(cv);
    g.clearRect(0, 0, w, h);
    const { out, onN } = envCurve(op);
    g.strokeStyle = 'rgba(0,0,0,0.12)';
    g.lineWidth = 1;
    g.beginPath();
    const kx = (onN / out.length) * w;
    g.moveTo(kx, 0); g.lineTo(kx, h);
    g.stroke();
    g.beginPath();
    for (let x = 0; x < w; x++) {
      const v = out[Math.floor((x / w) * out.length)];
      const y = h - 2 - (1 - v / 96) * (h - 4);
      if (x === 0) g.moveTo(x, y); else g.lineTo(x, y);
    }
    g.lineTo(w, h); g.lineTo(0, h); g.closePath();
    const col = isCar ? '13,148,136' : '217,119,6';
    g.fillStyle = `rgba(${col},0.18)`;
    g.fill();
    g.strokeStyle = `rgb(${col})`;
    g.lineWidth = 1.5 * (window.devicePixelRatio || 1);
    g.stroke();
  }

  // ------------------------------------------------------------------ 鍵盤・ドラムパッド
  const KBD_LOW = 36, KBD_HIGH = 96;
  const held = new Map();                 // 押さえているもの (ノート番号 or 'pad:n') → ボイス
  const voiceLastUse = new Array(NUM_VOICES).fill(0);
  let useCounter = 0;
  let kbdOctave = 3;
  const keyEls = new Map();

  function allocVoice() {
    const busy = new Map([...held.entries()].map(([n, v]) => [v, n]));
    let best = -1;
    for (let v = KEY_VOICE_START; v < NUM_VOICES; v++) {
      if (!busy.has(v) && (best < 0 || voiceLastUse[v] < voiceLastUse[best])) best = v;
    }
    if (best < 0) { // すべて押さえられている → 一番古いものを奪う
      for (let v = KEY_VOICE_START; v < NUM_VOICES; v++) if (best < 0 || voiceLastUse[v] < voiceLastUse[best]) best = v;
      held.delete(busy.get(best));
    }
    voiceLastUse[best] = ++useCounter;
    return best;
  }

  // key: 押さえているものの識別子。patch/note/pan を指定して鳴らす
  async function voiceOn(key, patch, note, pan) {
    if (held.has(key)) return;
    const v = allocVoice();
    held.set(key, v);
    try { await ensureAudio(); } catch (e) { return; }
    if (held.get(key) !== v) return; // 初期化を待つ間に離された
    const vel = +$('#velocity').value;
    post({ type: 'events', events: [{ t: 0, type: 'on', v, note, gain: Math.pow(vel / 127, 1.5), pan, patch }] });
  }
  function voiceOff(key) {
    const v = held.get(key);
    if (v == null) return;
    held.delete(key);
    post({ type: 'events', events: [{ t: 0, type: 'off', v }] });
  }
  const kbdNoteOn = (note) => { if (note >= 0 && note <= 127) voiceOn(note, curPatch, note, 64); };
  const kbdNoteOff = (note) => voiceOff(note);

  function buildKeyboard() {
    const kb = $('#keyboard');
    const isBlack = (n) => [1, 3, 6, 8, 10].includes(n % 12);
    const whites = [];
    for (let n = KBD_LOW; n <= KBD_HIGH; n++) if (!isBlack(n)) whites.push(n);
    const ww = 100 / whites.length;
    let wi = 0;
    for (let n = KBD_LOW; n <= KBD_HIGH; n++) {
      const k = document.createElement('div');
      k.dataset.note = n;
      if (isBlack(n)) {
        k.className = 'key black';
        k.style.left = `${wi * ww - ww * 0.32}%`;
        k.style.width = `${ww * 0.64}%`;
      } else {
        k.className = 'key white';
        k.style.left = `${wi * ww}%`;
        k.style.width = `${ww}%`;
        if (n % 12 === 0) k.innerHTML = `<span>${noteName(n)}</span>`;
        wi++;
      }
      kb.appendChild(k);
      keyEls.set(n, k);
    }

    // マウス・タッチ: ドラッグでグリッサンド
    const pointers = new Map();
    const noteAt = (x, y) => {
      const el = document.elementFromPoint(x, y);
      const key = el && el.closest && el.closest('.key');
      return key && kb.contains(key) ? +key.dataset.note : null;
    };
    kb.addEventListener('pointerdown', (e) => {
      const n = noteAt(e.clientX, e.clientY);
      if (n == null) return;
      e.preventDefault();
      kb.setPointerCapture(e.pointerId);
      pointers.set(e.pointerId, n);
      kbdNoteOn(n);
    });
    kb.addEventListener('pointermove', (e) => {
      if (!pointers.has(e.pointerId)) return;
      const n = noteAt(e.clientX, e.clientY);
      const old = pointers.get(e.pointerId);
      if (n === old) return;
      if (old != null) kbdNoteOff(old);
      pointers.set(e.pointerId, n);
      if (n != null) kbdNoteOn(n);
    });
    const up = (e) => {
      if (!pointers.has(e.pointerId)) return;
      const old = pointers.get(e.pointerId);
      pointers.delete(e.pointerId);
      if (old != null) kbdNoteOff(old);
    };
    kb.addEventListener('pointerup', up);
    kb.addEventListener('pointercancel', up);
  }

  function buildDrumPads() {
    const box = $('#drumPads');
    DRUM_KEYS.split('').forEach((k, i) => {
      const b = document.createElement('button');
      b.className = 'pad';
      b.innerHTML = `<b class="mono">${k}</b><span>${DRUM_JA[i]}</span>`;
      b.title = `R トラックの ${k}。右クリックで音色エディタに表示`;
      const id = DRUM_FIRST + i;
      const key = `pad:${i}`;
      b.addEventListener('pointerdown', (e) => {
        if (e.button !== 0) return;
        b.setPointerCapture(e.pointerId);
        b.classList.add('lit');
        voiceOn(key, id, bank[id].note, bank[id].pan);
      });
      const up = () => { b.classList.remove('lit'); voiceOff(key); };
      b.addEventListener('pointerup', up);
      b.addEventListener('pointercancel', up);
      b.addEventListener('contextmenu', (e) => { e.preventDefault(); selectPatch(id); $('.editor').scrollIntoView({ behavior: 'smooth' }); });
      box.appendChild(b);
    });
  }

  // PC キーボード (物理キー位置で判定するので配列に依存しない)
  const KEYMAP = {
    KeyZ: 0, KeyS: 1, KeyX: 2, KeyD: 3, KeyC: 4, KeyV: 5, KeyG: 6, KeyB: 7, KeyH: 8, KeyN: 9, KeyJ: 10, KeyM: 11,
    Comma: 12, KeyL: 13, Period: 14, Semicolon: 15, Slash: 16,
    KeyQ: 12, Digit2: 13, KeyW: 14, Digit3: 15, KeyE: 16, KeyR: 17, Digit5: 18, KeyT: 19, Digit6: 20, KeyY: 21,
    Digit7: 22, KeyU: 23, KeyI: 24, Digit9: 25, KeyO: 26, Digit0: 27, KeyP: 28,
  };
  const pcHeld = new Map(); // code → note

  function isTyping(e) {
    const t = e.target;
    return t && (t.tagName === 'TEXTAREA' || (t.tagName === 'INPUT' && t.type !== 'range' && t.type !== 'checkbox') || t.tagName === 'SELECT' || t.isContentEditable);
  }

  function setupPcKeys() {
    window.addEventListener('keydown', (e) => {
      if (isTyping(e) || e.ctrlKey || e.metaKey || e.altKey) return;
      if (e.code === 'ArrowLeft' || e.code === 'ArrowRight') {
        if (e.target && e.target.type === 'range') return;
        setOctave(kbdOctave + (e.code === 'ArrowRight' ? 1 : -1));
        e.preventDefault();
        return;
      }
      if (!(e.code in KEYMAP)) return;
      e.preventDefault();
      if (e.repeat || pcHeld.has(e.code)) return;
      const note = (kbdOctave + 1) * 12 + KEYMAP[e.code];
      pcHeld.set(e.code, note);
      kbdNoteOn(note);
    });
    window.addEventListener('keyup', (e) => {
      const note = pcHeld.get(e.code);
      if (note == null) return;
      pcHeld.delete(e.code);
      if (![...pcHeld.values()].includes(note)) kbdNoteOff(note);
    });
    window.addEventListener('blur', () => {
      for (const n of pcHeld.values()) kbdNoteOff(n);
      pcHeld.clear();
    });
  }

  function setOctave(o) {
    kbdOctave = clamp(o, 0, 7);
    $('#octave').textContent = `C${kbdOctave}`;
  }

  let lastKeyState = new Map();
  function updateKeyboardUI() {
    const now = new Map();
    for (const st of player.trackState.values()) for (const n of st.notes.values()) now.set(n, st.color);
    for (const n of held.keys()) if (typeof n === 'number') now.set(n, KBD_COLOR);
    for (const [n, el] of keyEls) {
      const c = now.get(n) || null;
      if ((lastKeyState.get(n) || null) === c) continue;
      if (c) { el.classList.add('lit'); el.style.setProperty('--lit', c); } else el.classList.remove('lit');
    }
    lastKeyState = now;
  }

  // ------------------------------------------------------------------ オシロスコープ
  const scopeBuf = new Float32Array(2048);
  function drawScope() {
    const cv = $('#scope');
    const { w, h, g } = fitCanvas(cv);
    g.clearRect(0, 0, w, h);
    g.strokeStyle = 'rgba(0,0,0,0.10)';
    g.lineWidth = 1;
    g.beginPath(); g.moveTo(0, h / 2); g.lineTo(w, h / 2); g.stroke();
    if (!engine.analyser) return;
    engine.analyser.getFloatTimeDomainData(scopeBuf);
    const N = scopeBuf.length, span = N / 2;
    let start = 0;
    for (let i = 1; i < N - span; i++) if (scopeBuf[i - 1] < 0 && scopeBuf[i] >= 0) { start = i; break; }
    g.strokeStyle = '#0d9488';
    g.lineWidth = 1.5 * (window.devicePixelRatio || 1);
    g.beginPath();
    for (let x = 0; x < w; x++) {
      const v = scopeBuf[start + Math.floor((x / w) * span)];
      const y = h / 2 - v * (h / 2) * 0.9;
      if (x === 0) g.moveTo(x, y); else g.lineTo(x, y);
    }
    g.stroke();
  }

  function frame() {
    const now = engine.ctx ? engine.ctx.currentTime : 0;
    updatePlayerUI(now);
    updateKeyboardUI();
    drawScope();
    requestAnimationFrame(frame);
  }

  // ------------------------------------------------------------------ 初期化
  // 編集中の曲 (MML テキスト) は localStorage に自動保存する
  const SONG_KEY = 'fme.song.v1';
  let songDirty = false;
  let saveSongTimer = 0;
  function saveSongSoon() {
    clearTimeout(saveSongTimer);
    saveSongTimer = setTimeout(() => {
      try { localStorage.setItem(SONG_KEY, JSON.stringify({ text: $('#mml').value, dirty: songDirty })); } catch (e) { /* 容量超過などは無視 */ }
    }, 400);
  }
  function markEdited() {
    songDirty = true;
    $('#songSelect').value = '-1';
    saveSongSoon();
  }

  // MML を差し替えて楽譜エディタなどへ知らせる (source: 'sample' | 'file' | 'restore')
  function setSongText(text, source) {
    stop();
    $('#mml').value = text;
    showErrors([]);
    const song = MML.compile(text);
    player.song = null;
    $('#position').textContent = `${fmtTime(0)} / ${fmtTime(song.duration)}`;
    window.dispatchEvent(new CustomEvent('fme:songloaded', { detail: { source } }));
  }

  function loadSong(i) {
    songDirty = false;
    setSongText(SAMPLE_SONGS[i].mml, 'sample');
    saveSongSoon();
  }

  // MIDI に書き出すときの GM の楽器番号 (拡張音色は近い GM 楽器、ドラム音色は 0)
  const gmOf = (patch) => (patch < 128 ? patch : bank[patch] && bank[patch].gm != null ? bank[patch].gm : PRESET_BANK[patch] && PRESET_BANK[patch].gm != null ? PRESET_BANK[patch].gm : 0);

  function downloadText(name, text, type = 'text/plain') {
    downloadBlob(name, new Blob([text], { type: `${type};charset=utf-8` }));
  }
  function downloadBlob(name, blob) {
    const a = document.createElement('a');
    a.href = URL.createObjectURL(blob);
    a.download = name;
    document.body.appendChild(a);
    a.click();
    a.remove();
    setTimeout(() => URL.revokeObjectURL(a.href), 5000);
  }

  function init() {
    // サンプル曲 (グループごと)
    const songSel = $('#songSelect');
    songSel.appendChild(new Option('編集中の曲 (自動保存)', -1));
    const groups = new Map();
    SAMPLE_SONGS.forEach((s, i) => {
      if (!groups.has(s.group)) {
        const g = document.createElement('optgroup');
        g.label = s.group;
        groups.set(s.group, g);
        songSel.appendChild(g);
      }
      groups.get(s.group).appendChild(new Option(s.name, i));
    });
    let saved = null;
    try { saved = JSON.parse(localStorage.getItem(SONG_KEY) || 'null'); } catch (e) { saved = null; }
    let lastSel = '0';
    if (saved && typeof saved.text === 'string' && saved.text.trim()) {
      songDirty = !!saved.dirty;
      const idx = SAMPLE_SONGS.findIndex((s) => s.mml === saved.text);
      lastSel = songDirty || idx < 0 ? '-1' : String(idx);
      songSel.value = lastSel;
      setSongText(saved.text, 'restore');
    } else {
      songSel.value = '0';
      loadSong(0);
    }
    songSel.addEventListener('change', () => {
      const i = +songSel.value;
      if (i < 0) { songSel.value = lastSel; return; }
      if (songDirty && !confirm('編集中の曲を破棄してサンプル曲を読み込みます。よろしいですか?\n(残したい場合は先に「MML 保存」でファイルに保存してください)')) {
        songSel.value = lastSel;
        return;
      }
      lastSel = songSel.value;
      loadSong(i);
    });
    $('#mml').addEventListener('input', () => { lastSel = '-1'; markEdited(); });
    const baseName = () => {
      const opt = songSel.selectedOptions[0];
      return (opt && +opt.value >= 0 ? opt.text : 'song').replace(/[\\/:*?"<>|「」]/g, '').trim() || 'song';
    };
    $('#btnSaveMml').addEventListener('click', () => {
      downloadText(`${baseName()}.mml`, $('#mml').value.replace(/\r?\n/g, '\r\n'));
    });
    $('#btnSaveMidi').addEventListener('click', () => {
      try {
        const { bytes, errors } = MIDIFile.fromMML($('#mml').value, { gmOf });
        showErrors(errors);
        downloadBlob(`${baseName()}.mid`, new Blob([bytes], { type: 'audio/midi' }));
      } catch (err) {
        showErrors([`MIDI 書き出しに失敗しました: ${err.message}`]);
      }
    });
    $('#fileMml').addEventListener('change', async (e) => {
      const f = e.target.files[0];
      e.target.value = '';
      if (!f) return;
      if (songDirty && !confirm('編集中の曲を破棄してファイルを読み込みます。よろしいですか?')) return;
      const buf = await f.arrayBuffer();
      const head = new Uint8Array(buf, 0, Math.min(4, buf.byteLength));
      const sig = String.fromCharCode(...head);
      if (/\.(mid|midi|rmi|smf)$/i.test(f.name) || sig === 'MThd' || sig === 'RIFF') {
        try {
          const { score, warnings } = MIDIFile.toScore(buf);
          const title = f.name.replace(/\.[^.]+$/, '');
          setSongText(window.FMScore.exportMML(score, `${title} (MIDI ファイルから変換)`), 'file');
          if (warnings.length) showErrors(warnings.map((w) => `MIDI 読み込み: ${w}`));
        } catch (err) {
          showErrors([`MIDI ファイルを読み込めませんでした: ${err.message}`]);
          return;
        }
      } else {
        setSongText(new TextDecoder().decode(buf), 'file');
      }
      lastSel = '-1';
      markEdited();
    });

    $('#btnPlay').addEventListener('click', () => play(0));
    $('#btnStop').addEventListener('click', stop);
    $('#btnWav').addEventListener('click', exportWav);
    $('#mml').addEventListener('keydown', (e) => {
      if (e.key === 'Enter' && (e.ctrlKey || e.metaKey)) { e.preventDefault(); play(0); }
      if (e.key === 'Escape') { e.preventDefault(); stop(); }
      if (e.key === 'Tab') { // タブ文字を入力できるように
        e.preventDefault();
        const t = e.target, a = t.selectionStart;
        t.setRangeText('\t', a, t.selectionEnd, 'end');
      }
    });
    $('#masterVol').addEventListener('input', () => {
      if (engine.master) engine.master.gain.setTargetAtTime(masterGain(), engine.ctx.currentTime, 0.02);
    });
    $('#audioState').addEventListener('click', () => ensureAudio());
    $('#btnPanic').addEventListener('click', () => {
      stop();
      held.clear();
      pcHeld.clear();
      post({ type: 'panic' });
    });

    // 音色エディタ
    buildEditor();
    refreshPatchSelect();
    refreshEditor();
    $('#patchSelect').addEventListener('change', (e) => selectPatch(+e.target.value));
    $('#patchPrev').addEventListener('click', () => selectPatch(curPatch - 1));
    $('#patchNext').addEventListener('click', () => selectPatch(curPatch + 1));
    $('#patchName').addEventListener('input', (e) => {
      bank[curPatch].name = e.target.value.slice(0, 24) || 'Patch';
      $('#patchSelect').selectedOptions[0].text = patchLabel(curPatch);
      saveBank();
    });
    $('#btnCopy').addEventListener('click', () => {
      clipboard = JSON.parse(JSON.stringify(bank[curPatch]));
      $('#btnPaste').disabled = false;
    });
    $('#btnPaste').addEventListener('click', () => {
      if (!clipboard) return;
      const keep = isDrum(curPatch) ? { note: bank[curPatch].note, pan: bank[curPatch].pan } : {};
      bank[curPatch] = sanitizePatch({ ...clipboard, ...keep }, curPatch);
      onPatchEdited();
      refreshPatchSelect();
      refreshEditor();
    });
    $('#btnResetPatch').addEventListener('click', () => {
      bank[curPatch] = sanitizePatch(PRESET_BANK[curPatch], curPatch);
      onPatchEdited();
      refreshPatchSelect();
      refreshEditor();
    });
    $('#btnResetAll').addEventListener('click', () => {
      if (!confirm('すべての音色 (ドラムを含む) をプリセットに戻します。よろしいですか?')) return;
      bank = presetBank();
      syncAllPatches();
      refreshPatchSelect();
      refreshEditor();
    });
    $('#btnExport').addEventListener('click', () => {
      const a = document.createElement('a');
      a.href = URL.createObjectURL(new Blob([JSON.stringify(bank, null, 1)], { type: 'application/json' }));
      a.download = 'fm-bank.json';
      document.body.appendChild(a);
      a.click();
      a.remove();
      setTimeout(() => URL.revokeObjectURL(a.href), 5000);
    });
    $('#fileImport').addEventListener('change', async (e) => {
      const f = e.target.files[0];
      e.target.value = '';
      if (!f) return;
      try {
        const arr = JSON.parse(await f.text());
        if (!Array.isArray(arr) || !arr.length) throw new Error('音色の配列ではありません');
        bank = bankFrom(arr.length === 140 ? migrateOld(arr) : arr);
        syncAllPatches();
        refreshPatchSelect();
        refreshEditor();
      } catch (err) {
        alert(`読み込めませんでした: ${err.message}`);
      }
    });

    // 鍵盤
    buildKeyboard();
    buildDrumPads();
    setupPcKeys();
    setOctave(kbdOctave);
    $('#octDown').addEventListener('click', () => setOctave(kbdOctave - 1));
    $('#octUp').addEventListener('click', () => setOctave(kbdOctave + 1));

    window.addEventListener('resize', drawPatchVisuals);
    updateAudioBadge();
    requestAnimationFrame(frame);
  }

  // ------------------------------------------------------------------ 楽譜エディタ (score.js) 向けの窓口
  let previewSeq = 0;
  window.FMApp = {
    getMML: () => $('#mml').value,
    // 楽譜エディタで編集した結果を MML 欄に書き戻す (再生中なら止める)
    setMML(text) {
      if ($('#mml').value === text) return;
      if (player.playing) stop();
      $('#mml').value = text;
      markEdited();
    },
    play: (fromSec) => play(fromSec),
    stop,
    isPlaying: () => player.playing,
    // 再生中なら曲の中の位置 (秒、ループ分は折り返す)、止まっていれば null
    songTime() {
      if (!player.playing || !engine.ctx || !player.song) return null;
      let t = engine.ctx.currentTime - player.startTime;
      if (t < 0) return null;
      if ($('#chkLoop').checked && player.song.duration > 0) t %= player.song.duration;
      return t;
    },
    // 楽譜に置いた音の試聴
    previewNote(patch, note, ms = 300, pan = 64) {
      if (note < 0 || note > 127) return;
      const key = `pv:${++previewSeq}`;
      voiceOn(key, bank[patch] ? patch : 0, note, pan);
      setTimeout(() => voiceOff(key), ms);
    },
    previewDrum(k, ms = 200) {
      const id = DRUM_FIRST + k;
      const key = `pv:${++previewSeq}`;
      voiceOn(key, id, bank[id].note, bank[id].pan);
      setTimeout(() => voiceOff(key), ms);
    },
    patchName: (i) => (bank[i] ? bank[i].name : '?'),
    gmOf,
    showErrors,
    PATCH_FAMILIES,
    DRUM_JA,
    trackColor,
    noteName,
  };

  init();
})();
