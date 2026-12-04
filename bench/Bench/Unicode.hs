module Bench.Unicode (benchmarks) where

import Lynceus

import Text.Megaparsec.Unicode

-- | The functions of "Text.Megaparsec.Unicode", measured on scripts that
-- take each of the paths through them.
benchmarks :: Group
benchmarks =
  group
    "unicode"
    [ bench "stringLength ASCII" (nf stringLength ascii),
      bench "stringLength Latin-1" (nf stringLength latin1),
      bench "stringLength Cyrillic" (nf stringLength cyrillic),
      bench "stringLength CJK" (nf stringLength cjk),
      bench "stringLength combining" (nf stringLength combining),
      bench "stringLength emoji" (nf stringLength emoji),
      bench "isWideChar" (nf (length . filter isWideChar) mixed),
      bench "isZeroWidthChar" (nf (length . filter isZeroWidthChar) mixed)
    ]
  where
    sample = take 10000 . cycle
    ascii = sample [' ' .. '~']
    latin1 = sample ['\x80' .. '\xff']
    cyrillic = sample ['\x400' .. '\x4ff']
    cjk = sample ['\x4e00' .. '\x4fff']
    combining = sample ['\x300' .. '\x36f']
    emoji = sample ['\x1f600' .. '\x1f64f']
    mixed =
      concatMap (take 2000) [ascii, latin1, cyrillic, cjk, combining, emoji]
