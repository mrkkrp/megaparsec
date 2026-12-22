{-# LANGUAGE OverloadedStrings #-}

module Bench.Layout (benchmarks) where

import Data.Char (isLetter)
import Data.Text (Text)
import Data.Text qualified as T
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L
import Text.Megaparsec.Layout qualified as Layout

-- | The parsers of "Text.Megaparsec.Layout", each measured in a loop over
-- input that it accepts.
benchmarks :: Group
benchmarks =
  group
    "layout"
    [ accepting "onside" (many word) (sample "word "),
      accepting "onside on new lines" (many word) (sample "word\n"),
      accepting
        "item"
        (many (Layout.item (some word)))
        (sample "fold alpha beta\n  gamma delta\n  epsilon\n"),
      accepting
        "block"
        (many (Layout.item (word *> Layout.block word)))
        (sample "item\n  item\n  item\n  item\n"),
      accepting
        "clause"
        (many (Layout.item (word *> Layout.clause word)))
        (sample "if\nelse\n"),
      accepting
        "exempt"
        (many (Layout.item (word *> parens (some word))))
        (sample "f (alpha\nbeta\ngamma)\n"),
      accepting
        "atLineStart"
        (many (Layout.atLineStart *> word))
        (sample "word\n")
    ]
  where
    sample s = T.pack (repeated (10000 `quot` length s) s)
    scn = L.space space1 empty empty
    symbol x = L.lexeme scn (Layout.onside (string x))
    parens p = symbol "(" *> Layout.exempt (p <* symbol ")")
    word :: Parser Text
    word = L.lexeme scn (Layout.onside (takeWhile1P Nothing isLetter))
