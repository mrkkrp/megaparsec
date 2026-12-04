module Bench.Run (benchmarks) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Void
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.State (initialState)

-- | What running a parser costs apart from the parsing itself, measured on
-- many one-character inputs.
benchmarks :: Group
benchmarks =
  group
    "run"
    [ bench "parse" (nf (fmap (parse p "")) good),
      bench "parse failure" (nf (fmap (parse p "")) bad),
      bench "parseMaybe" (nf (fmap (parseMaybe p)) good),
      bench "parseMaybe failure" (nf (fmap (parseMaybe p)) bad),
      bench "runParser'" (nf (fmap (runParser' p . initialState "")) good),
      bench "runParserT" (nfIO (traverse (runParserT pIO "") good)),
      bench
        "runParserT'"
        (nfIO (traverse (runParserT' pIO . initialState "") good))
    ]
  where
    p :: Parser Char
    p = single 'a'
    pIO :: ParsecT Void Text IO Char
    pIO = single 'a'
    good = replicate 10000 (T.singleton 'a')
    bad = replicate 10000 (T.singleton 'b')
