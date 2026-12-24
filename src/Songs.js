// 内蔵のサンプル曲。tools/gen_data.mjs が src/Songs/ の一覧と .mml をまとめたものを、ビルドのときに取り込む
import songs from '../builtin-songs.js';

export const builtin = songs;
