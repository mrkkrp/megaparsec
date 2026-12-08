{-# LANGUAGE MultiWayIf #-}

module Text.Megaparsec.LayoutSpec (spec) where

import Control.Monad
import Data.Char (isSpace)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Void
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.AdHoc
import Test.Hspec.Megaparsec.Tokens
import Text.Megaparsec
import Text.Megaparsec.Char qualified as C
import Text.Megaparsec.Char.Lexer qualified as L
import Text.Megaparsec.Error.Builder
import Text.Megaparsec.Layout
import Text.Megaparsec.TokenStream (TokenStream)

spec :: Spec
spec = do
  describe "offside" $ do
    it "checks tokens that begin a line against the item" $
      property $
        forAll ((,) <$> choose (0, 4) <*> choose (0, 4)) $ \(n0, n1) -> do
          let s = replicate n0 ' ' ++ "a\n" ++ replicate n1 ' ' ++ "b"
              p = sc *> item (word *> word)
          if n1 > n0
            then prs p s `shouldParse` "b"
            else
              prs p s
                `shouldFailWith` err
                  (n0 + 2 + n1)
                  (utok 'b' <> elabel (gt (n0 + 1)))
    it "does not check tokens that do not begin a line" $ do
      let p = sc *> item (lexeme (C.string "a\nb") *> word)
      prs p "  a\nb c" `shouldParse` "c"
    it "does not check tokens outside of items" $
      prs (many word) "a\nb\nc" `shouldParse` ["a", "b", "c"]
    it "treats a token that ends with a newline as ending its line" $
      prs (item (lexeme (C.string "a\n") *> word)) "a\nb"
        `shouldFailWith` err 2 (utok 'b' <> elabel (gt 1))
    it "does not record an end when the parser consumes nothing" $
      prs (sc *> item (word *> exempt (offside (pure ())) *> word)) "  a\n b"
        `shouldFailWith` err 5 (utok 'b' <> elabel (gt 3))
    it "counts columns with the tab width" $
      prs (sc *> item (word *> word)) "\ta\n    b"
        `shouldFailWith` err 7 (utok 'b' <> elabel (gt 9))

  describe "item" $ do
    it "checks its first token against the enclosing item" $
      prs (item (word *> item word)) "a\nb"
        `shouldFailWith` err 2 (utok 'b' <> elabel (gt 1))
    it "restores the enclosing reference" $
      prs (item (word *> item (word *> word) *> word)) "a b\n   c\n d"
        `shouldParse` "d"
    it "restores the enclosing reference after a failure" $ do
      let p = item (word *> withRecovery (const (pure ())) inner *> word)
          inner = void (item (word *> word *> symbol "!"))
      prs p "a b c\n d" `shouldParse` "d"

  describe "block" $ do
    it "works as intended" $
      property $
        forAll mkBlock $ \(l0, l1, l2, l3, l4) -> do
          let (c0, c1, c2, c3, c4) =
                (getCol l0, getCol l1, getCol l2, getCol l3, getCol l4)
              fragments = [l0, l1, l2, l3, l4]
              o i =
                getIndent (fragments !! i) + sum (length <$> take i fragments)
              s = concat fragments
              p = sc *> nested symbol <* eof
          if
            | c1 <= c0 ->
                prs p s
                  `shouldFailWith` err
                    (o 1)
                    (utok 'b' <> eeof <> elabel (gt c0))
            | c2 <= c1 ->
                prs p s `shouldFailWith` err (o 2) (utok 'c' <> elabel (gt c1))
            | c3 == c2 ->
                prs p s
                  `shouldFailWith` err
                    (o 3)
                    (utok 'b' <> eeof <> etoks "ccc" <> elabel (eq c1))
            | c3 /= c1 ->
                prs p s
                  `shouldFailWith` err
                    (o 3)
                    (utok 'b' <> eeof <> elabel (eq c1) <> elabel (eq c2))
            | c4 <= c3 ->
                prs p s `shouldFailWith` err (o 4) (utok 'c' <> elabel (gt c3))
            | otherwise ->
                prs p s
                  `shouldParse` ("aaa", [("bbb", ["ccc"]), ("bbb", ["ccc"])])
    it "may start in the middle of a line" $ do
      let p = item (symbol "let" *> block word <* symbol "in")
      prs p "let a\n    b\n in" `shouldParse` ["a", "b"]
    it "ends at a token that does not begin a line" $ do
      let p = item (symbol "let" *> block word <* symbol "in")
      prs p "let a in" `shouldParse` ["a"]
    it "ends at the end of input" $ do
      prs (block word) "a\nb\n" `shouldParse` ["a", "b"]
      prs' (block word) "a\nb\n" `succeedsLeaving` ""
    it "reports the indentation of every enclosing block" $ do
      let p = block lvl1 <* eof
          lvl1 = item (symbol "aaa" *> block lvl2)
          lvl2 = item (symbol "bbb" *> block lvl3)
          lvl3 = symbol "ccc"
          s = "aaa\n    bbb\n        ccc\n        ccc\n         x"
      prs p s
        `shouldFailWith` err
          45
          (utok 'x' <> eeof <> elabel (eq 1) <> elabel (eq 5) <> elabel (eq 9))

  describe "exempt" $ do
    it "lifts the offside rule" $ do
      let p =
            item (word *> symbol "(" *> exempt (some word <* symbol ")"))
      prs p "a (b\nc\n)" `shouldParse` ["b", "c"]
    it "restores the offside rule" $ do
      let p =
            item
              (word *> symbol "(" *> exempt (word <* symbol ")") *> word)
      prs p "a (b\n)\nc" `shouldFailWith` err 7 (utok 'c' <> elabel (gt 1))
    it "keeps blocks working" $ do
      let p =
            item (word *> symbol "(" *> exempt (block word <* symbol ")"))
      prs p "f (a\n   b)" `shouldParse` ["a", "b"]

  describe "on a stream of tokens" $ do
    it "checks tokens that begin a line against the item" $
      tprs (item (tword *> tword)) "  a\nb"
        `shouldBe` Left (err 1 (utok (Word "b") <> elabel (gt 3)) :| [])
    it "ends a block at a token at another column" $
      tprs (block (some tword)) "a\n  b\nc" `shouldBe` Right [["a", "b"], ["c"]]
    it "reports the indentation of a misaligned item" $
      tprs (block tword <* eof) "a\n b"
        `shouldBe` Left (err 1 (utok (Word "b") <> eeof <> elabel (eq 1)) :| [])
    it "tells whether a token begins a line" $
      tprs (tword *> atLineStart) "a\nb" `shouldBe` Right True
    it "agrees with a stream of characters" $
      property $
        forAll mkBlock $ \(l0, l1, l2, l3, l4) -> do
          let s = concat [l0, l1, l2, l3, l4]
          either (const Nothing) Just (tprs (nested tsymbol <* eof) s)
            `shouldBe` either
              (const Nothing)
              Just
              (prs (sc *> nested symbol <* eof) s)

  describe "atLineStart" $ do
    it "returns True at the start of input" $
      prs atLineStart "a" `shouldParse` True
    it "returns False after a token on the same line" $
      prs (word *> atLineStart) "a b" `shouldParse` False
    it "returns True after a token on a previous line" $
      prs (word *> atLineStart) "a\nb" `shouldParse` True

----------------------------------------------------------------------------
-- Helpers

sc :: Parser ()
sc = L.space (void (takeWhile1P Nothing isSpace)) empty empty

word :: Parser String
word = lexeme (some C.letterChar)

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc . offside

symbol :: String -> Parser String
symbol = lexeme . C.string

-- | Three levels of blocks, of which the second one is optional.
nested ::
  (TraversableStream s, MonadParsec e s m) =>
  (String -> m String) ->
  m (String, [(String, [String])])
nested sym = lvla
  where
    lvla = item ((,) <$> sym "aaa" <*> option [] (block lvlb))
    lvlb = item ((,) <$> sym "bbb" <*> block lvlc)
    lvlc = sym "ccc"

-- | A parser of tokens.
type TParser = Parsec Void (TokenStream Tok)

-- | Run a parser on the tokens of the given input.
tprs ::
  TParser a -> String -> Either (NonEmpty (ParseError (TokenStream Tok) Void)) a
tprs p s = either (Left . bundleErrors) Right (parse p "" (tokenize s))

-- | A word token.
tword :: TParser String
tword = offside (token f mempty)
  where
    f (Word w) = Just w
    f _ = Nothing

-- | A word token with the given text.
tsymbol :: String -> TParser String
tsymbol x = x <$ offside (single (Word x))

gt :: Int -> String
gt n = "indentation greater than " ++ show n

eq :: Int -> String
eq n = "indentation equal to " ++ show n

mkBlock :: Gen (String, String, String, String, String)
mkBlock =
  (,,,,)
    <$> mkIndent "aaa" 0
    <*> mkIndent "bbb" 2
    <*> mkIndent "ccc" 4
    <*> mkIndent "bbb" 2
    <*> mkIndent' "ccc" 4

mkIndent :: String -> Int -> Gen String
mkIndent x n = (++) <$> mkIndent' x n <*> eol
  where
    eol = frequency [(5, return "\n"), (1, (scaleDown . listOf1 . return) '\n')]

mkIndent' :: String -> Int -> Gen String
mkIndent' x n = concat <$> sequence [spc, sym, tra]
  where
    spc = frequency [(5, vectorOf n itm), (1, scaleDown (listOf itm))]
    tra = scaleDown (listOf itm)
    itm = elements " \t"
    sym = return x

getIndent :: String -> Int
getIndent = length . takeWhile isSpace

getCol :: String -> Int
getCol =
  unPos
    . sourceColumn
    . strSourcePos defaultTabWidth (initialPos "")
    . takeWhile isSpace
