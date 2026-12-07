{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Text.Megaparsec.Byte.LexerSpec (spec) where

import Control.Applicative
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.String (fromString)
import Data.Void
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.AdHoc
  ( failsLeaving,
    shouldFailWith,
    shouldParse,
    succeedsLeaving,
    toChar,
  )
import Test.Hspec.Megaparsec.Lexer
import Test.Hspec.Megaparsec.Numbers
import Text.Megaparsec
import qualified Text.Megaparsec.Byte as B
import Text.Megaparsec.Byte.Lexer
import Text.Megaparsec.Error.Builder
import Text.Megaparsec.State (initialState)

type Parser = Parsec Void ByteString

spec :: Spec
spec = do
  describe "skipLineComment" $ do
    context "when there is no newline at the end of line" $
      it "is picked up successfully" $ do
        let p = space B.space1 (skipLineComment "//") empty <* eof
            s = "  // this line comment doesn't have a newline at the end "
        prs p s `shouldParse` ()
        prs' p s `succeedsLeaving` ""
    it "inner characters are labelled properly" $ do
      let p = skipLineComment "//" <* empty
          s = "// here we go"
      prs p s `shouldFailWith` err (B.length s) (elabel "character")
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
            let p = skipBlockComment (fromString start) (fromString end)
                s = fromString (start ++ body)
            case blockCommentRest False start end body of
              Just r -> prs' p s `succeedsLeaving` fromString r
              Nothing ->
                prs p s
                  `shouldFailWith` err
                    (B.length s)
                    (ueof <> etoks (fromString end))

  describe "skipBlockCommentNested" $ do
    context "when the comment is not closed"
      $ it "signals correct parse error"
      $ prs (skipBlockCommentNested "/*" "*/") "/* a /* b */ c"
        `shouldFailWith` err 14 (ueof <> etoks "*/" <> etoks "/*")
    context "when it runs into nested block comments" $
      it "parses them all right" $ do
        let p =
              space
                B.space1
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
            let p = skipBlockCommentNested (fromString start) (fromString end)
                s = fromString (start ++ body)
            case blockCommentRest True start end body of
              Just r -> prs' p s `succeedsLeaving` fromString r
              Nothing ->
                prs p s
                  `shouldFailWith` err
                    (B.length s)
                    (ueof <> etoks (fromString end) <> etoks (fromString start))

  numberSpec @ByteString
    (fromIntegral . fromEnum)
    toChar
    decimal
    binary
    octal
    hexadecimal
    scientific
    float
    (signed (hidden B.space))

----------------------------------------------------------------------------
-- Helpers

prs ::
  -- | Parser to run
  Parser a ->
  -- | Input for the parser
  ByteString ->
  -- | Result of parsing
  Either (ParseErrorBundle ByteString Void) a
prs p = parse p ""

prs' ::
  -- | Parser to run
  Parser a ->
  -- | Input for the parser
  ByteString ->
  -- | Result of parsing
  (State ByteString Void, Either (ParseErrorBundle ByteString Void) a)
prs' p s = runParser' p (initialState "" s)
