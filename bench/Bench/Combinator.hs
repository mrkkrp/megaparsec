{-# LANGUAGE OverloadedStrings #-}

module Bench.Combinator (benchmarks) where

import qualified Data.Text as T
import Lynceus

import Bench.Utils
import Text.Megaparsec

-- | The combinators of "Control.Monad.Combinators", which "Text.Megaparsec"
-- re-exports, measured on one-token parsers.
benchmarks :: Group
benchmarks =
  group
    "combinator"
    [ accepting "between" (many (between (single '(') (single ')') a)) ps,
      accepting "choice" (many (choice (map single "jihgfedcba"))) letters,
      accepting "count" (count n a) as,
      accepting "count'" (count' 0 n a) as,
      accepting "eitherP" (many (eitherP (single 'b') a)) as,
      accepting "endBy" (endBy a comma) acommas,
      accepting "endBy1" (endBy1 a comma) acommas,
      accepting "many" (many a) as,
      accepting "manyTill" (manyTill a dot) asdot,
      accepting "manyTill_" (manyTill_ a dot) asdot,
      accepting "some" (some a) as,
      accepting "someTill" (someTill a dot) asdot,
      accepting "someTill_" (someTill_ a dot) asdot,
      accepting "option" (many (option 'c' a <* single 'b')) abbs,
      accepting "optional" (many (optional a <* single 'b')) abbs,
      accepting "sepBy" (sepBy a comma) acommas',
      accepting "sepBy1" (sepBy1 a comma) acommas',
      accepting "sepEndBy" (sepEndBy a comma) acommas,
      accepting "sepEndBy1" (sepEndBy1 a comma) acommas,
      accepting "skipMany" (skipMany a) as,
      accepting "skipSome" (skipSome a) as,
      accepting "skipCount" (skipCount n a) as,
      accepting "skipManyTill" (skipManyTill a dot) asdot,
      accepting "skipSomeTill" (skipSomeTill a dot) asdot
    ]
  where
    n = 10000
    a :: Parser Char
    a = single 'a'
    comma = single ','
    dot = single '.'
    as = T.replicate n "a"
    asdot = as <> "."
    acommas = T.replicate (n `quot` 2) "a,"
    acommas' = T.dropEnd 1 acommas
    abbs = T.replicate (n `quot` 3) "abb"
    ps = T.replicate (n `quot` 3) "(a)"
    letters = T.pack (take n (cycle ['a' .. 'j']))
