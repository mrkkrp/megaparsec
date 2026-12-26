module Text.Megaparsec.TokenStreamSpec (spec) where

import Data.List (unfoldr)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Void
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.Tokens
import Text.Megaparsec
import Text.Megaparsec.Error.Builder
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
    it "returns where the last token ends at and past the end of input" $ do
      start 6 (tokenize "f (x,\n   y)") `shouldBe` (2, 6)
      start 8 (tokenize "f (x,\n   y)") `shouldBe` (2, 6)
    it "returns the initial position when there are no tokens" $
      start 0 (tokenize "  \n  ") `shouldBe` (1, 1)
    it "reaches an offset in steps as at once" $
      forAll offsets $ \(s, o1, o2) -> do
        let pst = initialPosState "" s
        reachOffsetNoLine o2 (reachOffsetNoLine o1 pst)
          `shouldBe` reachOffsetNoLine o2 pst
    it "does not go back to an earlier offset" $
      forAll offsets $ \(s, o1, o2) -> do
        let pst = reachOffsetNoLine o2 (initialPosState "" s)
        reachOffsetNoLine o1 pst `shouldBe` pst

  describe "reachOffsetEnd" $ do
    it "returns where the token before the offset ends" $ do
      end 4 (tokenize "f (x,\n   y)") `shouldBe` (1, 6)
      end 6 (tokenize "f (x,\n   y)") `shouldBe` (2, 6)
    it "returns where the first token starts at offset 0" $
      end 0 (tokenize "  f") `shouldBe` (1, 3)
    it "returns the initial position when there are no tokens" $
      end 0 (tokenize "  \n  ") `shouldBe` (1, 1)
    it "reaches an offset in steps as at once" $
      forAll offsets $ \(s, o1, o2) -> do
        let pst = initialPosState "" s
        reachOffsetEnd o2 (reachOffsetNoLine o1 pst)
          `shouldBe` reachOffsetEnd o2 pst

  describe "reachOffset" $ do
    it "returns the line of the token with tabs expanded" $
      fst (reachOffset 1 (initialPosState "" (tokenize "f\n\tx")))
        `shouldBe` Just "        x"
    it "expands tabs with the tab width of the state" $ do
      let pst = initialPosState "" (tokenize "f\n\tx")
      fst (reachOffset 1 pst{pstateTabWidth = mkPos 4})
        `shouldBe` Just "    x"
    it "reaches an offset in steps as at once" $
      forAll offsets $ \(s, o1, o2) -> do
        let pst = initialPosState "" s
        reachOffset o2 (reachOffsetNoLine o1 pst)
          `shouldBe` reachOffset o2 pst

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
    it "underlines unexpected tokens on several lines to the end of the line" $
      failure' (chunk [Word "x", Word "y", Word "z"]) "ab cd\ne"
        `shouldBe` "1:1:\n  |\n1 | ab cd\n  | ^^^^^^\nunexpected \"ab\" \"cd\" \"e\"\nexpecting \"x\" \"y\" \"z\"\n"
    it "underlines the tokens a custom component covers" $
      renderFancy 0 (fancy (ErrorCustom (Covering 2))) "ab  cd ef"
        `shouldBe` "1:1:\n  |\n1 | ab  cd ef\n  | ^^^^^^\ncovering\n"
    it "underlines the token where a parser fails" $
      failure' (single (Word "f") *> fail "bad") "f abc"
        `shouldBe` "1:3:\n  |\n1 | f abc\n  |   ^^^\nbad\n"
    it "underlines the tokens of the longest fancy component" $
      renderFancy
        0
        (fancy (ErrorFail "bad") <> fancy (ErrorCustom (Covering 2)))
        "ab  cd ef"
        `shouldBe` "1:1:\n  |\n1 | ab  cd ef\n  | ^^^^^^\nbad\ncovering\n"
    it "marks a custom component past the last token with one column" $
      renderFancy 3 (fancy (ErrorCustom (Covering 2))) "ab cd ef"
        `shouldBe` "1:9:\n  |\n1 | ab cd ef\n  |         ^\ncovering\n"
    it "reports end of input after the last token" $
      failure' (single (Word "f") *> single (Sym '(')) "f  "
        `shouldBe` "1:2:\n  |\n1 | f  \n  |  ^\nunexpected end of input\nexpecting '('\n"
    it "reports end of input at the start when there are no tokens" $
      failure' (single (Word "f")) ""
        `shouldBe` "1:1:\n  |\n1 | <empty line>\n  | ^\nunexpected end of input\nexpecting \"f\"\n"
    it "shows every error of a bundle with its line" $ do
      let e1 = err 1 (utok (Sym '(') <> etok (Word "x"))
          e2 = err 4 (utok (Word "y") <> etok (Sym ')'))
          bundle :: ParseErrorBundle (TokenStream Tok) Void
          bundle =
            ParseErrorBundle
              (e1 :| [e2])
              (initialPosState "" (tokenize "f (x,\n   y)"))
      errorBundlePretty bundle
        `shouldBe` "1:3:\n  |\n1 | f (x,\n  |   ^\nunexpected '('\nexpecting \"x\"\n\n2:4:\n  |\n2 |    y)\n  |    ^\nunexpected \"y\"\nexpecting ')'\n"

----------------------------------------------------------------------------
-- Helpers

-- | A parser of tokens.
type P = Parsec Void (TokenStream Tok)

-- | A custom error component that covers the given number of tokens.
newtype Covering = Covering Int
  deriving (Eq, Ord, Show)

instance ShowErrorComponent Covering where
  showErrorComponent _ = "covering"
  errorComponentLen (Covering n) = n

-- | Line and column where the token at the given offset starts.
start :: Int -> TokenStream Tok -> (Int, Int)
start o s =
  line (pstateSourcePos (reachOffsetNoLine o (initialPosState "" s)))

-- | Line and column where the token before the given offset ends.
end :: Int -> TokenStream Tok -> (Int, Int)
end o s = line (fst (reachOffsetEnd o (initialPosState "" s)))

-- | A stream of tokens and two offsets in order, up to two past the end.
offsets :: Gen (TokenStream Tok, Int, Int)
offsets = do
  s <- tokenize <$> listOf (elements "ab (,\n\t ")
  let n = length (unfoldr take1_ s)
  o1 <- choose (0, n + 2)
  o2 <- choose (o1, n + 2)
  pure (s, o1, o2)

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

-- | Render a fancy error at the given offset of the given input.
renderFancy :: Int -> EF Covering -> String -> String
renderFancy o xs s =
  errorBundlePretty
    (ParseErrorBundle (errFancy o xs :| []) (initialPosState "" (tokenize s)))
