{-# LANGUAGE OverloadedStrings #-}

module Bench.Char.Lexer (benchmarks) where

import Data.Char (isLetter)
import Data.Scientific (Scientific)
import Data.Text qualified as T
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

-- | The parsers of "Text.Megaparsec.Char.Lexer", each measured in a loop
-- over lexemes that it accepts.
benchmarks :: Group
benchmarks =
  group
    "char-lexer"
    [ accepting "space" (skipMany (single 'x' *> sc)) (sample "x \n\t "),
      accepting
        "space line comment"
        (skipMany (single 'x' *> sc))
        (sample "x -- a comment\n"),
      accepting
        "space block comment"
        (skipMany (single 'x' *> sc))
        (sample "x {- a comment -} "),
      accepting
        "space nested comment"
        (skipMany (single 'x' *> scNested))
        (sample "x {- a {- nested -} comment -} "),
      accepting
        "lexeme"
        (many (L.lexeme sc (takeWhile1P Nothing isLetter)))
        (sample "word "),
      accepting "symbol" (many (L.symbol sc "let")) (sample "let "),
      accepting
        "symbol'"
        (many (L.symbol' sc "let"))
        (sample "let LET Let "),
      accepting
        "skipLineComment"
        (skipMany (L.skipLineComment "--" *> newline))
        (sample "-- a comment that goes on to the end of the line\n"),
      accepting
        "skipBlockComment"
        (skipMany (L.skipBlockComment "{-" "-}"))
        (sample "{- a comment that goes on for some characters -}"),
      accepting
        "skipBlockCommentNested"
        (skipMany (L.skipBlockCommentNested "{-" "-}"))
        (sample "{- a comment {- with {- nested -} -} comments -}"),
      accepting
        "charLiteral"
        (many L.charLiteral)
        (T.pack (repeated 70 "a\\n\\t\\\\\\x41\\1234\\SOH\\^A\\DELz")),
      accepting
        "decimal"
        (many (decimal <* single ' '))
        (sample "1234567 "),
      accepting
        "decimal Integer"
        (L.decimal :: Parser Integer)
        (T.replicate 2000 "7"),
      accepting
        "binary"
        (many ((L.binary :: Parser Int) <* single ' '))
        (sample "1011001 "),
      accepting
        "octal"
        (many ((L.octal :: Parser Int) <* single ' '))
        (sample "1234567 "),
      accepting
        "hexadecimal"
        (many ((L.hexadecimal :: Parser Int) <* single ' '))
        (sample "12abCDef "),
      accepting
        "scientific"
        (many ((L.scientific :: Parser Scientific) <* single ' '))
        (sample "123 1.5 1e10 1.25e-3 "),
      accepting
        "float"
        (many ((L.float :: Parser Double) <* single ' '))
        (sample "1.5 1e10 1.25e-3 "),
      accepting
        "signed"
        (many (L.signed hspace decimal <* single ' '))
        (sample "+12 -34 56 ")
    ]
  where
    sample s = T.pack (repeated (10000 `quot` length s) s)
    sc = L.space space1 lineComment (L.skipBlockComment "{-" "-}")
    lineComment = L.skipLineComment "--"
    scNested = L.space space1 empty (L.skipBlockCommentNested "{-" "-}")
    decimal :: Parser Int
    decimal = L.decimal
