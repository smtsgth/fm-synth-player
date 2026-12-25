// プリセット音色 (src/Presets.json)。tools/gen_data.mjs が確かめてまとめたものを、ビルドのときに取り込む
import patches from '../presets-data.js';

export const presetBank = patches;
