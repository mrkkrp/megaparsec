{-# LANGUAGE OverloadedStrings #-}

module Bench.Char.Lexer (benchmarks) where

import Data.Char (isLetter)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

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
        "indentLevel"
        (many (L.indentLevel <* anySingle))
        (sample "a"),
      accepting
        "indentGuard"
        (many (L.indentGuard scn GT pos1 *> word))
        (sample "\n  item"),
      accepting
        "nonIndented"
        (many (L.nonIndented scn word))
        (T.intercalate "\n" (replicate 2000 "item")),
      accepting
        "indentBlock none"
        (many (L.indentBlock scn (L.IndentNone <$> word)))
        (sample "item\n"),
      accepting
        "indentBlock many"
        (many (L.indentBlock scn (L.IndentMany Nothing pure word <$ word)))
        (sample "item\n  item\n  item\n  item\n"),
      accepting
        "indentBlock some"
        (many (L.indentBlock scn (L.IndentSome Nothing pure word <$ word)))
        (sample "item\n  item\n  item\n  item\n"),
      accepting
        "lineFold"
        (many (L.lineFold scn (\sc' -> word `sepBy1` try sc' <* scn)))
        (sample "fold alpha beta\n  gamma delta\n  epsilon\n"),
      accepting
        "incorrectIndent"
        (many (L.incorrectIndent EQ pos1 pos1 <|> anySingle))
        (sample "a"),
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
    scn = L.space space1 empty empty
    word :: Parser Text
    word = L.lexeme hspace (takeWhile1P Nothing isLetter)
    decimal :: Parser Int
    decimal = L.decimal
