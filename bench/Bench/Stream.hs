{-# LANGUAGE TypeFamilies #-}

module Bench.Stream (benchmarks) where

import Control.DeepSeq
import Data.Char (ord)
import Data.Sequence qualified as S
import Data.Text qualified as T
import Data.Void
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Byte qualified as B
import Text.Megaparsec.Byte.Lexer qualified as BL
import Text.Megaparsec.Char qualified as C
import Text.Megaparsec.Char.Lexer qualified as CL
import Text.Megaparsec.TokenStream

-- | The instances of 'Stream', each measured on primitives that call every
-- method of the class.
benchmarks :: Group
benchmarks =
  group "stream" . concat $
    [ primitives "String" id id C.eol CL.decimal,
      primitives "Text" T.pack id C.eol CL.decimal,
      primitives "lazy Text" lazyText id C.eol CL.decimal,
      primitives "Seq" S.fromList id C.eol CL.decimal,
      primitives "ByteString" utf8 byte B.eol BL.decimal,
      primitives "lazy ByteString" lazyBytes byte B.eol BL.decimal,
      primitives "TokenStream" spanned id C.eol CL.decimal
    ]
  where
    byte = fromIntegral . ord
    spanned =
      tokenStream T.empty . fmap (\t -> (initialPos "", t, initialPos ""))

-- | Measure the primitives on a stream.
primitives ::
  forall s.
  (Stream s, NFData (Tokens s)) =>
  -- | Name of the stream
  String ->
  -- | How to make a stream of ASCII characters
  (String -> s) ->
  -- | How to make a token of an ASCII character
  (Char -> Token s) ->
  -- | 'C.eol' for the stream
  Parsec Void s (Tokens s) ->
  -- | 'CL.decimal' for the stream
  Parsec Void s Int ->
  [Bench]
primitives name make token' eol decimal =
  [ accepting
      (name <> " satisfy")
      (skipMany (satisfy (/= semicolon)))
      (make (repeated n "abcdefgh")),
    accepting
      (name <> " tokens")
      (skipMany (chunk (tokensToChunk @s (token' <$> "abcdefgh"))))
      (make (repeated n "abcdefgh")),
    accepting
      (name <> " takeWhileP")
      (skipMany (takeWhileP Nothing (/= semicolon) *> single semicolon))
      (make (repeated n "abcdefg;")),
    accepting
      (name <> " takeP")
      (skipMany (takeP Nothing 8))
      (make (repeated n "abcdefgh")),
    accepting
      (name <> " eol")
      (many (takeWhileP Nothing (\x -> x /= cr && x /= lf) *> eol))
      (make (repeated (n `quot` 2) "abcdefg\nabcdef\r\n")),
    accepting
      (name <> " decimal")
      (many (decimal <* single semicolon))
      (make (repeated n "1234567;"))
  ]
  where
    n = 1250
    semicolon = token' ';'
    cr = token' '\r'
    lf = token' '\n'
{-# INLINE primitives #-}
