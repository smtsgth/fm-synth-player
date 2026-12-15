export const clearIntervalImpl = (id) => () => { clearInterval(id); };
export const readSavedSong = (s) => {
  try {
    const o = JSON.parse(s);
    if (o && typeof o.text === 'string') return { ok: true, text: o.text, dirty: !!o.dirty };
  } catch (e) { /* 壊れたデータは無視 */ }
  return { ok: false, text: '', dirty: false };
};
