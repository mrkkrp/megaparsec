{-# LANGUAGE OverloadedStrings #-}

module Bench.Byte.Lexer (benchmarks) where

import Data.ByteString.Char8 qualified as B8
import Data.Scientific (Scientific)
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Byte
import Text.Megaparsec.Byte.Lexer qualified as L

-- | The parsers of "Text.Megaparsec.Byte.Lexer", each measured in a loop
-- over lexemes that it accepts.
benchmarks :: Group
benchmarks =
  group
    "byte-lexer"
    [ accepting "space" (skipMany (single 120 *> sc)) (sample "x \n\t "),
      accepting
        "space line comment"
        (skipMany (single 120 *> sc))
        (sample "x -- a comment\n"),
      accepting
        "space block comment"
        (skipMany (single 120 *> sc))
        (sample "x {- a comment -} "),
      accepting
        "space nested comment"
        (skipMany (single 120 *> scNested))
        (sample "x {- a {- nested -} comment -} "),
      accepting
        "lexeme"
        (many (L.lexeme sc (takeWhile1P Nothing (/= 32))))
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
      accepting "decimal" (many (decimal <* single 32)) (sample "1234567 "),
      accepting
        "decimal Integer"
        (L.decimal :: ByteParser Integer)
        (B8.replicate 2000 '7'),
      accepting
        "binary"
        (many ((L.binary :: ByteParser Int) <* single 32))
        (sample "1011001 "),
      accepting
        "octal"
        (many ((L.octal :: ByteParser Int) <* single 32))
        (sample "1234567 "),
      accepting
        "hexadecimal"
        (many ((L.hexadecimal :: ByteParser Int) <* single 32))
        (sample "12abCDef "),
      accepting
        "scientific"
        (many ((L.scientific :: ByteParser Scientific) <* single 32))
        (sample "123 1.5 1e10 1.25e-3 "),
      accepting
        "float"
        (many ((L.float :: ByteParser Double) <* single 32))
        (sample "1.5 1e10 1.25e-3 "),
      accepting
        "signed"
        (many (L.signed hspace decimal <* single 32))
        (sample "+12 -34 56 ")
    ]
  where
    sample s = B8.pack (repeated (10000 `quot` length s) s)
    sc :: ByteParser ()
    sc = L.space space1 lineComment (L.skipBlockComment "{-" "-}")
    lineComment = L.skipLineComment "--"
    scNested :: ByteParser ()
    scNested = L.space space1 empty (L.skipBlockCommentNested "{-" "-}")
    decimal :: ByteParser Int
    decimal = L.decimal
