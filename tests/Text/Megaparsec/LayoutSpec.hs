{-# LANGUAGE MultiWayIf #-}

module Text.Megaparsec.LayoutSpec (spec) where

import Control.Monad
import Data.Char (isSpace)
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.AdHoc
import Text.Megaparsec
import Text.Megaparsec.Char qualified as C
import Text.Megaparsec.Char.Lexer qualified as L
import Text.Megaparsec.Error.Builder
import Text.Megaparsec.Layout

spec :: Spec
spec = do
  describe "lexeme" $ do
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
      let p = sc *> item (lexeme sc (C.string "a\nb") *> word)
      prs p "  a\nb c" `shouldParse` "c"
    it "does not check tokens outside of items" $
      prs (many word) "a\nb\nc" `shouldParse` ["a", "b", "c"]
    it "counts columns with the tab width" $
      prs (sc *> item (word *> word)) "\ta\n    b"
        `shouldFailWith` err 7 (utok 'b' <> elabel (gt 9))

  describe "symbol" $
    it "parses the chunk and the white space after it" $ do
      let p = symbol sc "ab"
      prs p "ab \n " `shouldParse` "ab"
      prs' p "ab \n " `succeedsLeaving` ""

  describe "item" $ do
    it "checks its first token against the enclosing item" $
      prs (item (word *> item word)) "a\nb"
        `shouldFailWith` err 2 (utok 'b' <> elabel (gt 1))
    it "restores the enclosing reference" $
      prs (item (word *> item (word *> word) *> word)) "a b\n   c\n d"
        `shouldParse` "d"
    it "restores the enclosing reference after a failure" $ do
      let p = item (word *> withRecovery (const (pure ())) inner *> word)
          inner = void (item (word *> word *> symbol sc "!"))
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
              p = sc *> lvla <* eof
              lvla = item ((,) <$> symbol sc "aaa" <*> option [] (block lvlb))
              lvlb = item ((,) <$> symbol sc "bbb" <*> block lvlc)
              lvlc = symbol sc "ccc"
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
      let p = item (symbol sc "let" *> block word <* symbol sc "in")
      prs p "let a\n    b\n in" `shouldParse` ["a", "b"]
    it "ends at a token that does not begin a line" $ do
      let p = item (symbol sc "let" *> block word <* symbol sc "in")
      prs p "let a in" `shouldParse` ["a"]
    it "ends at the end of input" $ do
      prs (block word) "a\nb\n" `shouldParse` ["a", "b"]
      prs' (block word) "a\nb\n" `succeedsLeaving` ""
    it "reports the indentation of every enclosing block" $ do
      let p = block lvl1 <* eof
          lvl1 = item (symbol sc "aaa" *> block lvl2)
          lvl2 = item (symbol sc "bbb" *> block lvl3)
          lvl3 = symbol sc "ccc"
          s = "aaa\n    bbb\n        ccc\n        ccc\n         x"
      prs p s
        `shouldFailWith` err
          45
          (utok 'x' <> eeof <> elabel (eq 1) <> elabel (eq 5) <> elabel (eq 9))

  describe "exempt" $ do
    it "lifts the offside rule" $ do
      let p =
            item (word *> symbol sc "(" *> exempt (some word <* symbol sc ")"))
      prs p "a (b\nc\n)" `shouldParse` ["b", "c"]
    it "restores the offside rule" $ do
      let p =
            item
              (word *> symbol sc "(" *> exempt (word <* symbol sc ")") *> word)
      prs p "a (b\n)\nc" `shouldFailWith` err 7 (utok 'c' <> elabel (gt 1))
    it "keeps blocks working" $ do
      let p =
            item (word *> symbol sc "(" *> exempt (block word <* symbol sc ")"))
      prs p "f (a\n   b)" `shouldParse` ["a", "b"]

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
word = lexeme sc (some C.letterChar)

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
