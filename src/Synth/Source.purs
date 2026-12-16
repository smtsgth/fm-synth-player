-- | 音源ワークレットのソース (Synth.Worklet を別に束ねた JS)。ビルド時に文字列として埋め込まれる
module Synth.Source (workletSource) where

foreign import workletSource :: String
