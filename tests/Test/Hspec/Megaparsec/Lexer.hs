-- |
-- Module      :  Test.Hspec.Megaparsec.Lexer
-- Copyright   :  © 2026–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Helpers for the tests of the character and byte lexers.
module Test.Hspec.Megaparsec.Lexer
  ( commentDelimiters,
    blockCommentRest,
  )
where

import Data.List (isPrefixOf)
import Test.QuickCheck

-- | Pairs of block comment delimiters, some of which overlap.
commentDelimiters :: Gen (String, String)
commentDelimiters =
  elements
    [ ("/*", "*/"),
      ("{-", "-}"),
      ("<!--", "-->"),
      ("/*", "**/"),
      ("**", "**")
    ]

-- | What remains of the input after a block comment whose start delimiter
-- has been consumed, or 'Nothing' if the comment is not closed. The first
-- argument says whether comments nest.
blockCommentRest :: Bool -> String -> String -> String -> Maybe String
blockCommentRest nested start end = go (1 :: Int)
  where
    go 0 r = Just r
    go n r
      | end `isPrefixOf` r = go (n - 1) (drop (length end) r)
      | nested && start `isPrefixOf` r = go (n + 1) (drop (length start) r)
      | _ : r' <- r = go n r'
      | otherwise = Nothing
