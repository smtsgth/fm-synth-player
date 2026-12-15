// テスト用: window.FMScore.score で今の楽譜を見られるようにする
export const setScoreGlobal = (get) => () => {
  const g = window.FMScore || (window.FMScore = {});
  Object.defineProperty(g, 'score', { get: () => get(), configurable: true });
};
