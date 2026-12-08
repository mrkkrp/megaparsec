{-# LANGUAGE OverloadedStrings #-}

module Bench.Derived (benchmarks) where

import Control.DeepSeq
import Data.Char (isLetter)
import Data.Set qualified as E
import Data.Text (Text)
import Data.Text qualified as T
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Char (newline)
import Text.Megaparsec.Internal (withParsecT)

-- | The functions of "Text.Megaparsec" that are defined in terms of the
-- primitives, measured in loops.
benchmarks :: Group
benchmarks =
  group
    "derived"
    [ accepting "single" (many (single 'a')) as,
      accepting "satisfy" (many (satisfy isLetter)) as,
      accepting "anySingle" (many anySingle) as,
      accepting "anySingleBut" (many (anySingleBut 'b')) as,
      accepting
        "oneOf"
        (many (oneOf digits))
        (T.pack (take n (cycle digits))),
      accepting "noneOf" (many (noneOf digits)) as,
      accepting "chunk" (many (chunk "abcd")) abcds,
      accepting
        "match"
        (many (match (takeWhile1P Nothing isLetter) <* single ' '))
        words',
      accepting "takeRest" takeRest as,
      accepting "atEnd" (many (atEnd *> anySingle)) as,
      accepting "failure" (many (failure Nothing E.empty <|> anySingle)) as,
      accepting
        "fancyFailure"
        (many (fancyFailure (E.singleton (ErrorFail "")) <|> anySingle))
        as,
      accepting
        "unexpected"
        (many (unexpected EndOfInput <|> anySingle))
        as,
      accepting' "customFailure" customFailures as,
      accepting "region" (many (region id anySingle)) as,
      rejecting
        "registerParseError"
        (skipMany (getOffset >>= registerParseError . failed >> anySingle))
        as',
      rejecting
        "registerFailure"
        (skipMany (registerFailure Nothing E.empty >> anySingle))
        as',
      rejecting
        "registerFancyFailure"
        (skipMany (registerFancyFailure E.empty >> anySingle))
        as',
      accepting "getInput" (skipCount n getInput) T.empty,
      accepting "setInput" (skipCount n (setInput T.empty)) T.empty,
      accepting
        "getSourcePos"
        (many (getSourcePos <* takeWhileP Nothing (/= '\n') <* newline))
        (T.pack (document 1000)),
      accepting "getOffset" (skipCount n getOffset) T.empty,
      accepting "setOffset" (skipCount n (setOffset 0)) T.empty,
      accepting
        "setParserState"
        (skipCount n (getParserState >>= setParserState))
        T.empty,
      accepting
        "withParsecT"
        (many (withParsecT id (pure ()) *> withParsecT id anySingle))
        as,
      accepting' "withParsecT failure" customFailuresMapped as
    ]
  where
    n = 10000
    as = T.replicate n "a"
    as' = T.replicate 1000 "a"
    abcds = T.replicate (n `quot` 4) "abcd"
    words' = T.replicate (n `quot` 8) "abcdefg "
    failed o = TrivialError o Nothing E.empty
    digits = "0123456789" :: String

-- | A custom error component.
newtype Custom = Custom Int
  deriving (Eq, Ord)

instance NFData Custom where
  rnf (Custom x) = rnf x

-- | A parser that signals a custom error before every token it takes.
customFailures :: Parsec Custom Text String
customFailures = many (customFailure (Custom 0) <|> anySingle)

-- | Like 'customFailures', but the errors are signaled by an inner parser
-- with another error component, before and after it consumes input.
customFailuresMapped :: Parsec Custom Text String
customFailuresMapped =
  many
    ( inner (customFailure 0)
        <|> try (inner (single 'a' *> customFailure 0))
        <|> anySingle
    )
  where
    inner = withParsecT Custom
