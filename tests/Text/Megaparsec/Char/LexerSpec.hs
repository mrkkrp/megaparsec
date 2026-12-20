{-# LANGUAGE TypeFamilies #-}

module Text.Megaparsec.Char.LexerSpec (spec) where

import Control.Monad
import Data.Char hiding (ord)
import Data.List (isInfixOf)
import Data.Maybe
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.AdHoc
import Test.Hspec.Megaparsec.Lexer
import Test.Hspec.Megaparsec.Numbers
import Text.Megaparsec
import Text.Megaparsec.Char qualified as C
import Text.Megaparsec.Char.Lexer
import Text.Megaparsec.Error.Builder

spec :: Spec
spec = do
  describe "space" $
    it "consumes any sort of white space" $
      property $
        forAll mkWhiteSpace $ \s -> do
          prs scn s `shouldParse` ()
          prs' scn s `succeedsLeaving` ""

  describe "symbol" $
    context "when stream begins with the symbol" $
      it "parses the symbol and trailing whitespace" $
        property $
          forAll mkSymbol $ \s -> do
            let p = symbol scn y
                y = takeWhile (not . isSpace) s
            prs p s `shouldParse` y
            prs' p s `succeedsLeaving` ""

  describe "symbol'" $
    context "when stream begins with the symbol" $
      it "parses the symbol and trailing whitespace" $
        property $
          forAll mkSymbol $ \s -> do
            let p = symbol' scn y'
                y' = toUpper <$> y
                y = takeWhile (not . isSpace) s
            prs p s `shouldParse` y
            prs' p s `succeedsLeaving` ""

  describe "skipLineComment" $ do
    context "when there is no newline at the end of line" $
      it "is picked up successfully" $ do
        let p = skipLineComment "//"
            s = "// this line comment doesn't have a newline at the end "
        prs p s `shouldParse` ()
        prs' p s `succeedsLeaving` ""
    it "inner characters are labelled properly" $ do
      let p = skipLineComment "//" <* empty
          s = "// here we go"
      prs p s `shouldFailWith` err (length s) (elabel "character")
      prs' p s `failsLeaving` ""

  describe "skipBlockComment" $ do
    it "skips a simple block comment" $ do
      let p = skipBlockComment "/*" "*/"
          s = "/* here we go */foo!"
      prs p s `shouldParse` ()
      prs' p s `succeedsLeaving` "foo!"
    it "fails on an unclosed comment" $
      prs (skipBlockComment "/*" "*/") "/* abc"
        `shouldFailWith` err 6 (ueof <> etoks "*/")
    it "stops at the first end delimiter" $
      property $
        forAll commentDelimiters $ \(start, end) ->
          forAll (listOf (elements (start ++ end ++ "a"))) $ \body -> do
            let p = skipBlockComment start end
                s = start ++ body
            case blockCommentRest False start end body of
              Just r -> prs' p s `succeedsLeaving` r
              Nothing ->
                prs p s `shouldFailWith` err (length s) (ueof <> etoks end)

  describe "skipBlockCommentNested" $ do
    context "when the comment is not closed"
      $ it "signals correct parse error"
      $ prs (skipBlockCommentNested "/*" "*/") "/* a /* b */ c"
        `shouldFailWith` err 14 (ueof <> etoks "*/" <> etoks "/*")
    context "when it runs into nested block comments" $
      it "parses them all right" $ do
        let p =
              space
                (void C.spaceChar)
                empty
                (skipBlockCommentNested "/*" "*/")
                <* eof
            s = " /* foo bar /* baz */ quux */ "
        prs p s `shouldParse` ()
        prs' p s `succeedsLeaving` ""
    it "stops at the end delimiter that closes the comment" $
      property $
        forAll commentDelimiters $ \(start, end) ->
          forAll (listOf (elements (start ++ end ++ "a"))) $ \body -> do
            let p = skipBlockCommentNested start end
                s = start ++ body
            case blockCommentRest True start end body of
              Just r -> prs' p s `succeedsLeaving` r
              Nothing ->
                prs p s
                  `shouldFailWith` err
                    (length s)
                    (ueof <> etoks end <> etoks start)

  describe "charLiteral" $ do
    let p = charLiteral
    context "when stream begins with a literal character" $
      it "parses it" $
        property $ \ch -> do
          let s = showLitChar ch ""
          prs p s `shouldParse` ch
          prs' p s `succeedsLeaving` ""
    context "when stream begins with escapes and empty escapes" $
      it "parses them as readLitChar does" $
        property $
          forAll (listOf1 (elements "\\\\&nt0x1^ASOHz")) $ \s ->
            case listToMaybe (readLitChar (take 10 s)) of
              Just (ch, r) -> do
                prs p s `shouldParse` ch
                prs' p s `succeedsLeaving` (r ++ drop 10 s)
              Nothing ->
                prs p s
                  `shouldFailWith` err
                    0
                    (utoks (take 1 s) <> elabel "literal character")
    context "when stream does not begin with a literal character" $
      it "signals correct parse error" $
        do
          let s = "\\"
          prs p s
            `shouldFailWith` err 0 (utok '\\' <> elabel "literal character")
          prs' p s `failsLeaving` s
    context "when stream is empty"
      $ it "signals correct parse error"
      $ prs p "" `shouldFailWith` err 0 (ueof <> elabel "literal character")
    context "when given a long escape sequence" $
      it "parses it correctly" $
        property $ \s' -> do
          let s = "\\1114111\\&" ++ s'
          prs p s `shouldParse` '\1114111'
          prs' p s `succeedsLeaving` s'

  numberSpec @String
    id
    id
    decimal
    binary
    octal
    hexadecimal
    scientific
    float
    (signed (hidden C.space))

----------------------------------------------------------------------------
-- Helpers

mkWhiteSpace :: Gen String
mkWhiteSpace = concat <$> listOf whiteUnit
  where
    whiteUnit = oneof [whiteChars, whiteLine, whiteBlock]

mkSymbol :: Gen String
mkSymbol = (++) <$> symbolName <*> whiteChars

whiteChars :: Gen String
whiteChars = scaleDown $ listOf (elements "\t\n ")

whiteLine :: Gen String
whiteLine = commentOut <$> arbitrary `suchThat` goodEnough
  where
    commentOut x = "//" ++ x ++ "\n"
    goodEnough x = '\n' `notElem` x

whiteBlock :: Gen String
whiteBlock = commentOut <$> arbitrary `suchThat` goodEnough
  where
    commentOut x = "/*" ++ x ++ "*/"
    goodEnough x = not $ "*/" `isInfixOf` x

symbolName :: Gen String
symbolName = listOf $ arbitrary `suchThat` isAlphaNum

scn :: Parser ()
scn = space C.space1 l b
  where
    l = skipLineComment "//"
    b = skipBlockComment "/*" "*/"
