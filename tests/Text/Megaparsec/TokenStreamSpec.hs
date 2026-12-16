module Text.Megaparsec.TokenStreamSpec (spec) where

import Data.List (unfoldr)
import Data.Void
import Test.Hspec

import Test.Hspec.Megaparsec.Tokens
import Text.Megaparsec
import Text.Megaparsec.State (initialPosState)
import Text.Megaparsec.TokenStream (TokenStream)

spec :: Spec
spec = do
  describe "take1_"
    $ it "returns the tokens in order"
    $ unfoldr take1_ (tokenize "f (x,\n   y)")
      `shouldBe` [Word "f", Sym '(', Word "x", Sym ',', Word "y", Sym ')']

  describe "reachOffsetNoLine" $ do
    it "returns where the token at the offset starts" $ do
      start 2 (tokenize "f (x,\n   y)") `shouldBe` (1, 4)
      start 4 (tokenize "f (x,\n   y)") `shouldBe` (2, 4)
    it "returns where the last token ends at the end of input" $
      start 6 (tokenize "f (x,\n   y)") `shouldBe` (2, 6)

  describe "reachOffsetEnd" $ do
    it "returns where the token before the offset ends" $ do
      end 4 (tokenize "f (x,\n   y)") `shouldBe` (1, 6)
      end 6 (tokenize "f (x,\n   y)") `shouldBe` (2, 6)
    it "returns where the first token starts at offset 0" $
      end 0 (tokenize "  f") `shouldBe` (1, 3)

  describe "reachOffset"
    $ it "returns the line of the token with tabs expanded"
    $ fst (reachOffset 1 (initialPosState "" (tokenize "f\n\tx")))
      `shouldBe` Just "        x"

  describe "parsing" $ do
    it "matches tokens without positions" $
      parse
        (single (Word "f") *> satisfy (== Sym '(') :: P Tok)
        ""
        (tokenize "f (")
        `shouldBe` Right (Sym '(')
    it "gives spans with getSourcePos and getEndPos" $ do
      let p :: P (SourcePos, SourcePos)
          p = do
            s <- getSourcePos
            _ <- single (Word "a") *> single (Word "b")
            e <- getEndPos
            pure (s, e)
      fmap (both line) (parse p "" (tokenize "a b\n  c"))
        `shouldBe` Right ((1, 1), (1, 4))
    it "shows the offending line in errors" $
      failure' (single (Word "f") *> single (Sym '(')) "f x\n"
        `shouldBe` "1:3:\n  |\n1 | f x\n  |   ^\nunexpected \"x\"\nexpecting '('\n"
    it "underlines unexpected tokens with the space between them" $
      failure' (chunk [Word "x", Word "y"]) "a   b"
        `shouldBe` "1:1:\n  |\n1 | a   b\n  | ^^^^^\nunexpected \"a\" \"b\"\nexpecting \"x\" \"y\"\n"
    it "reports end of input after the last token" $
      failure' (single (Word "f") *> single (Sym '(')) "f  "
        `shouldBe` "1:2:\n  |\n1 | f  \n  |  ^\nunexpected end of input\nexpecting '('\n"

----------------------------------------------------------------------------
-- Helpers

-- | A parser of tokens.
type P = Parsec Void (TokenStream Tok)

-- | Line and column where the token at the given offset starts.
start :: Int -> TokenStream Tok -> (Int, Int)
start o s =
  line (pstateSourcePos (reachOffsetNoLine o (initialPosState "" s)))

-- | Line and column where the token before the given offset ends.
end :: Int -> TokenStream Tok -> (Int, Int)
end o s = line (fst (reachOffsetEnd o (initialPosState "" s)))

-- | Line and column of a position.
line :: SourcePos -> (Int, Int)
line p = (unPos (sourceLine p), unPos (sourceColumn p))

-- | Apply a function to both components of a pair.
both :: (a -> b) -> (a, a) -> (b, b)
both f (x, y) = (f x, f y)

-- | Render the error of a parser that fails on the given input.
failure' :: P a -> String -> String
failure' p s =
  case parse p "" (tokenize s) of
    Left e -> errorBundlePretty e
    Right _ -> "the parser succeeds"
