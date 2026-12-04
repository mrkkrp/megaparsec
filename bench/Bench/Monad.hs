{-# LANGUAGE OverloadedStrings #-}

module Bench.Monad (benchmarks) where

import qualified Control.Applicative as A
import Control.Monad.Fix (mfix)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Semigroup (sconcat)
import Data.Text (Text)
import qualified Data.Text as T
import Lynceus

import Bench.Utils
import Text.Megaparsec

-- | The instances that make 'ParsecT' a monad with failure and choice,
-- measured on loops of one-token parsers.
benchmarks :: Group
benchmarks =
  group
    "monad"
    [ accepting "pure" (skipCount 10000 (pure ())) T.empty,
      accepting "fmap" (many (succ <$> anySingle)) as,
      accepting "ap" (many ((,) <$> anySingle <*> anySingle)) as,
      accepting "liftA2" (many (liftA2 (,) anySingle anySingle)) as,
      accepting "then" (many (anySingle *> anySingle)) as,
      accepting "before" (many (anySingle <* anySingle)) as,
      accepting "bind" (many (anySingle >>= single)) as,
      accepting "alternative" (many (single 'b' <|> single 'a')) as,
      accepting
        "alternative empty"
        (many (anySingle *> (single 'b' <|> pure 'c')))
        as,
      accepting
        "alternative failure"
        ( count 1000 $
            (,)
              <$> observing (try (single 'a' *> single 'b') <|> single 'c')
              <*> observing (single 'c' <|> try (single 'a' *> single 'b'))
              <* anySingle
        )
        (T.replicate 1000 "a"),
      accepting "empty" (many (empty <|> anySingle)) as,
      accepting "fail" (many (fail "fail" <|> anySingle)) as,
      accepting "<>" (many (a <> a)) as,
      accepting "sconcat" (many (sconcat (a :| [a]))) as,
      accepting "mempty" (many (a <> mempty)) as,
      accepting "mconcat" (many (mconcat [a, a, a, a])) as,
      accepting "mfix" (many (mfix (\ ~(_, x) -> (,) x <$> anySingle))) as,
      accepting "Alternative many" (A.many (single 'a')) as,
      accepting "Alternative some" (A.some (single 'a')) as
    ]
  where
    a :: Parser Text
    a = chunk "a"
    as = T.replicate 10000 "a"
