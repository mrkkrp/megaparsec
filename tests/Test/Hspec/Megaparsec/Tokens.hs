-- |
-- Module      :  Test.Hspec.Megaparsec.Tokens
-- Copyright   :  © 2026–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- A small lexer for the tests of token streams.
module Test.Hspec.Megaparsec.Tokens
  ( Tok (..),
    tokenize,
  )
where

import Data.Char (isAlphaNum, isSpace)
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Void

import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.TokenStream

-- | A token with the positions where it starts and ends.
type S = (SourcePos, Tok, SourcePos)

-- | A lexer of characters.
type Lexer = Parsec Void String

-- | A token: a word of letters and digits, or any other character.
data Tok = Word String | Sym Char
  deriving (Eq, Ord, Show)

instance VisualStream (TokenStream Tok) where
  showTokens = unwords . fmap showTok . NE.toList
    where
      showTok (Word w) = show w
      showTok (Sym c) = show c
  tokensLength = sum . fmap len
    where
      len (Word w) = length w
      len (Sym _) = 1

-- | Split the input into tokens, leaving out white space.
tokenize :: String -> TokenStream Tok
tokenize s =
  case parse (space *> many spanned <* eof :: Lexer [S]) "" s of
    Left e -> error (errorBundlePretty e)
    Right ts -> tokenStream (T.pack s) ts
  where
    spanned = do
      start <- getSourcePos
      t <-
        Word <$> some alphaNumChar
          <|> Sym <$> satisfy (\c -> not (isSpace c || isAlphaNum c))
      end <- getSourcePos
      (start, t, end) <$ space
