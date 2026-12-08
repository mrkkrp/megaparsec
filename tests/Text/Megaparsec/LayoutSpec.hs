{-# LANGUAGE MultiWayIf #-}

module Text.Megaparsec.LayoutSpec (spec) where

import Control.Monad
import Data.Char (isSpace)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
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
  describe "onside" $ do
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
                  (utok 'b' <> eindentGT (n0 + 1))
    it "does not check tokens that do not begin a line" $ do
      let p = sc *> item (lexeme (C.string "a\nb") *> word)
      prs p "  a\nb c" `shouldParse` "c"
    it "does not check tokens outside of items" $
      prs (many word) "a\nb\nc" `shouldParse` ["a", "b", "c"]
    it "has its expectation replaced by an enclosing label" $
      prs (item (word *> (word <?> "thing"))) "a\nb"
        `shouldFailWith` err 2 (utok 'b' <> elabel "thing")
    it "treats a token that ends with a newline as ending its line" $
      prs (item (lexeme (C.string "a\n") *> word)) "a\nb"
        `shouldFailWith` err 2 (utok 'b' <> eindentGT 1)
    it "does not record an end when the parser consumes nothing" $
      prs (sc *> item (word *> exempt (onside (pure ())) *> word)) "  a\n b"
        `shouldFailWith` err 5 (utok 'b' <> eindentGT 3)
    it "counts columns with the tab width" $
      prs (sc *> item (word *> word)) "\ta\n    b"
        `shouldFailWith` err 7 (utok 'b' <> eindentGT 9)

  describe "item" $ do
    it "checks its first token against the enclosing item" $
      prs (item (word *> item word)) "a\nb"
        `shouldFailWith` err 2 (utok 'b' <> eindentGT 1)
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
                    (utok 'b' <> eeof <> eindentGT c0)
            | c2 <= c1 ->
                prs p s `shouldFailWith` err (o 2) (utok 'c' <> eindentGT c1)
            | c3 == c2 ->
                prs p s
                  `shouldFailWith` err
                    (o 3)
                    (utok 'b' <> eeof <> etoks "ccc" <> eindentEQ c1)
            | c3 /= c1 ->
                prs p s
                  `shouldFailWith` err
                    (o 3)
                    (utok 'b' <> eeof <> eindentEQ c1 <> eindentEQ c2)
            | c4 <= c3 ->
                prs p s `shouldFailWith` err (o 4) (utok 'c' <> eindentGT c3)
            | otherwise ->
                prs p s
                  `shouldParse` ( "aaa",
                                  [("bbb", "ccc" :| []), ("bbb", "ccc" :| [])]
                                )
    it "may start in the middle of a line" $ do
      let p = item (symbol "let" *> block word <* symbol "in")
      prs p "let a\n    b\n in" `shouldParse` ("a" :| ["b"])
    it "ends at a token that does not begin a line" $ do
      let p = item (symbol "let" *> block word <* symbol "in")
      prs p "let a in" `shouldParse` ("a" :| [])
    it "ends at the end of input" $ do
      prs (block word) "a\nb\n" `shouldParse` ("a" :| ["b"])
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
          (utok 'x' <> eeof <> eindentEQ 1 <> eindentEQ 5 <> eindentEQ 9)

  describe "clause" $ do
    it "lets its first token begin a line at the item's column" $
      prs (item (word *> clause (symbol "else" *> word))) "a\nelse b"
        `shouldParse` "b"
    it "checks its first token against the item" $
      prs (sc *> item (word *> clause (symbol "else"))) "  a\nelse"
        `shouldFailWith` err 4 (utok 'e' <> eindentGT 3)
    it "checks its other tokens against the item" $
      prs (item (word *> clause (symbol "else" *> word))) "a\nelse\nb"
        `shouldFailWith` err 7 (utok 'b' <> eindentGT 1)
    it "attaches else to the if at its column" $ do
      let p = sc *> block stmt <* eof
          x = Simple "x" :| []
          y = Simple "y" :| []
      prs p "if a:\n  if b:\n    x\nelse:\n  y"
        `shouldParse` (If "a" (If "b" x Nothing :| []) (Just y) :| [])
      prs p "if a:\n  if b:\n    x\n  else: y"
        `shouldParse` (If "a" (If "b" x (Just y) :| []) Nothing :| [])

  describe "exempt" $ do
    it "lifts the offside rule" $ do
      let p =
            item (word *> symbol "(" *> exempt (some word <* symbol ")"))
      prs p "a (b\nc\n)" `shouldParse` ["b", "c"]
    it "restores the offside rule" $ do
      let p =
            item
              (word *> symbol "(" *> exempt (word <* symbol ")") *> word)
      prs p "a (b\n)\nc" `shouldFailWith` err 7 (utok 'c' <> eindentGT 1)
    it "does not check a token that follows it on the same line" $ do
      let p =
            sc
              *> item
                (word *> symbol "(" *> exempt (word <* symbol ")") *> word)
      prs p "  a (b\n) c" `shouldParse` "c"
    it "keeps blocks working" $ do
      let p =
            item (word *> symbol "(" *> exempt (block word <* symbol ")"))
      prs p "f (a\n   b)" `shouldParse` ("a" :| ["b"])

  describe "on a stream of tokens" $ do
    it "checks tokens that begin a line against the item" $
      tprs (item (tword *> tword)) "  a\nb"
        `shouldBe` Left (err 1 (utok (Word "b") <> eindentGT 3) :| [])
    it "ends a block at a token at another column" $
      tprs (block (some tword)) "a\n  b\nc"
        `shouldBe` Right (["a", "b"] :| [["c"]])
    it "reports the indentation of a misaligned item" $
      tprs (block tword <* eof) "a\n b"
        `shouldBe` Left (err 1 (utok (Word "b") <> eeof <> eindentEQ 1) :| [])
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
    it "tells a suite from a simple statement" $ do
      let p = sc *> block stmt <* eof
      prs p "if a:\n  x\n  y\nz"
        `shouldParse` ( If "a" (Simple "x" :| [Simple "y"]) Nothing
                          :| [Simple "z"]
                      )
      prs p "if a: x\nz"
        `shouldParse` (If "a" (Simple "x" :| []) Nothing :| [Simple "z"])
      prs p "if a:\nx" `shouldFailWith` err 6 (utok 'x' <> eindentGT 1)
      prs p "if a: x\n      y"
        `shouldFailWith` err
          14
          (utok 'y' <> etoks "else" <> eeof <> eindentEQ 1)

----------------------------------------------------------------------------
-- Helpers

sc :: Parser ()
sc = L.space (void (takeWhile1P Nothing isSpace)) empty empty

word :: Parser String
word = lexeme (some C.letterChar)

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc . onside

symbol :: String -> Parser String
symbol = lexeme . C.string

data Stmt = If String (NonEmpty Stmt) (Maybe (NonEmpty Stmt)) | Simple String
  deriving (Eq, Show)

stmt :: Parser Stmt
stmt =
  choice
    [ If
        <$> (symbol "if" *> word <* symbol ":")
        <*> suite
        <*> optional (clause (symbol "else" *> symbol ":" *> suite)),
      simple
    ]
  where
    simple = Simple <$> word
    suite = do
      b <- atLineStart
      if b then block stmt else pure <$> simple

-- | Three levels of blocks, of which the second one is optional.
nested ::
  (TraversableStream s, MonadParsec e s m) =>
  (String -> m String) ->
  m (String, [(String, NonEmpty String)])
nested sym = lvla
  where
    lvla = item ((,) <$> sym "aaa" <*> option [] (NE.toList <$> block lvlb))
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
tword = onside (token f mempty)
  where
    f (Word w) = Just w
    f _ = Nothing

-- | A word token with the given text.
tsymbol :: String -> TParser String
tsymbol x = x <$ onside (single (Word x))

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
