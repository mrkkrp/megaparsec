{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Text.Megaparsec.ByteSpec (spec) where

import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Char hiding (isSpace)
import Data.Either (isRight)
import Data.Maybe (fromMaybe)
import Data.Void
import Data.Word (Word8)
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.AdHoc hiding (Parser, prs, prs')
import Text.Megaparsec
import Text.Megaparsec.Byte
import Text.Megaparsec.Error.Builder
import Text.Megaparsec.State (initialState)

type Parser = Parsec Void ByteString

spec :: Spec
spec = do
  describe "newline" $
    checkStrLit "newline" "\n" (tokenToChunk @B.ByteString <$> newline)

  describe "crlf" $
    checkStrLit "crlf newline" "\r\n" crlf

  describe "eol" $ do
    context "when stream begins with a newline" $
      it "succeeds returning the newline" $
        property $ \s -> do
          let s' = "\n" <> s
          prs eol s' `shouldParse` "\n"
          prs' eol s' `succeedsLeaving` s
    context "when stream begins with CRLF sequence" $
      it "parses the CRLF sequence" $
        property $ \s -> do
          let s' = "\r\n" <> s
          prs eol s' `shouldParse` "\r\n"
          prs' eol s' `succeedsLeaving` s
    context "when stream begins with '\\r', but it's not followed by '\\n'" $
      it "signals correct parse error" $
        property $ \ch ->
          ch /= 10 ==> do
            let s = "\r" <> B.singleton ch
            prs eol s
              `shouldFailWith` err 0 (utoks s <> elabel "end of line")
    context "when input stream is '\\r'"
      $ it "signals correct parse error"
      $ prs eol "\r"
        `shouldFailWith` err
          0
          (utok 13 <> elabel "end of line")
    context "when stream does not begin with newline or CRLF sequence" $
      it "signals correct parse error" $
        property $ \ch s ->
          (ch /= 13 && ch /= 10) ==> do
            let s' = B.singleton ch <> s
            prs eol s'
              `shouldFailWith` err
                0
                (utoks (B.take 2 s') <> elabel "end of line")
    context "when stream is empty"
      $ it "signals correct parse error"
      $ prs eol ""
        `shouldFailWith` err
          0
          (ueof <> elabel "end of line")

  describe "tab" $
    checkStrLit "tab" "\t" (tokenToChunk @B.ByteString <$> tab)

  describe "space" $ do
    it "consumes space up to first non-space character" $
      property $ \s' -> do
        let (s0, s1) = B.partition isSpace s'
            s = s0 <> s1
        prs space s `shouldParse` ()
        prs' space s `succeedsLeaving` s1
    it "leaves a hint where it stops" $
      property $ \s' -> do
        let (s0, s1) = B.partition isSpace s'
        prs (space <* empty) (s0 <> s1)
          `shouldFailWith` err (B.length s0) (elabel "white space")

  describe "hspace" $ do
    it "consumes space up to first non-space character" $
      property $ \s' -> do
        let (s0, s1) = B.partition isHSpace s'
            s = s0 <> s1
        prs hspace s `shouldParse` ()
        prs' hspace s `succeedsLeaving` s1
    it "leaves a hint where it stops" $
      property $ \s' -> do
        let (s0, s1) = B.partition isHSpace s'
        prs (hspace <* empty) (s0 <> s1)
          `shouldFailWith` err (B.length s0) (elabel "white space")

  describe "space1" $ do
    context "when stream does not start with a space character" $
      it "signals correct parse error" $
        property $ \ch s' ->
          not (isSpace ch) ==> do
            let (s0, s1) = B.partition isSpace s'
                s = B.singleton ch <> s0 <> s1
            prs space1 s
              `shouldFailWith` err 0 (utok ch <> elabel "white space")
            prs' space1 s `failsLeaving` s
    context "when stream starts with a space character" $
      it "consumes space up to first non-space character" $
        property $ \s' -> do
          let (s0, s1) = B.partition isSpace s'
              s = " " <> s0 <> s1
          prs space1 s `shouldParse` ()
          prs' space1 s `succeedsLeaving` s1
    context "when stream is empty"
      $ it "signals correct parse error"
      $ prs space1 "" `shouldFailWith` err 0 (ueof <> elabel "white space")

  describe "hspace1" $ do
    context "when stream does not start with a space character" $
      it "signals correct parse error" $
        property . forAll (oneof [elements [10, 13], arbitrary]) $ \ch s' ->
          not (isHSpace ch) ==> do
            let (s0, s1) = B.partition isHSpace s'
                s = B.singleton ch <> s0 <> s1
            prs hspace1 s
              `shouldFailWith` err 0 (utok ch <> elabel "white space")
            prs' hspace1 s `failsLeaving` s
    context "when stream starts with a space character" $
      it "consumes space up to first non-space character" $
        property $ \s' -> do
          let (s0, s1) = B.partition isHSpace s'
              s = " " <> s0 <> s1
          prs hspace1 s `shouldParse` ()
          prs' hspace1 s `succeedsLeaving` s1
    context "when stream is empty"
      $ it "signals correct parse error"
      $ prs hspace1 "" `shouldFailWith` err 0 (ueof <> elabel "white space")

  describe "controlChar" $
    checkByteClass "control character" (isControl . toChar) controlChar

  describe "spaceChar" $
    checkByteClass "white space" isSpace spaceChar

  describe "upperChar" $
    checkByteClass "uppercase letter" (isUpper . toChar) upperChar

  describe "lowerChar" $
    checkByteClass "lowercase letter" (isLower . toChar) lowerChar

  describe "letterChar" $
    checkByteClass "letter" (isLetter . toChar) letterChar

  describe "alphaNumChar" $
    checkByteClass "alphanumeric character" (isAlphaNum . toChar) alphaNumChar

  describe "printChar" $
    checkByteClass "printable character" (isPrint . toChar) printChar

  describe "digitChar" $
    checkByteClass "digit" (`elem` [48 .. 57]) digitChar

  describe "binDigitChar" $
    checkByteClass "binary digit" (`elem` [48, 49]) binDigitChar

  describe "octDigitChar" $
    checkByteClass "octal digit" (`elem` [48 .. 55]) octDigitChar

  describe "hexDigitChar" $
    checkByteClass
      "hexadecimal digit"
      (`elem` ([48 .. 57] ++ [97 .. 102] ++ [65 .. 70]))
      hexDigitChar

  describe "asciiChar" $
    checkByteClass "ASCII character" (< 128) asciiChar

  describe "char'" $ do
    it "accepts exactly the byte and its counterparts in the other case" $
      [ (c, w)
      | c <- [minBound .. maxBound],
        w <- [minBound .. maxBound],
        let expected = w == liftChar toLower c || w == liftChar toUpper c,
        isRight (prs (char' c) (B.singleton w)) /= expected
      ]
        `shouldBe` []
    context "when stream begins with the character specified as argument" $
      it "parses the character" $
        property $ \ch s -> do
          let sl = B.cons (liftChar toLower ch) s
              su = B.cons (liftChar toUpper ch) s
              st = B.cons (liftChar toTitle ch) s
          prs (char' ch) sl `shouldParse` liftChar toLower ch
          prs (char' ch) su `shouldParse` liftChar toUpper ch
          prs (char' ch) st `shouldParse` liftChar toTitle ch
          prs' (char' ch) sl `succeedsLeaving` s
          prs' (char' ch) su `succeedsLeaving` s
          prs' (char' ch) st `succeedsLeaving` s
    context "when stream does not begin with the character specified as argument" $
      it "signals correct parse error" $
        property $ \ch ch' s ->
          not (casei ch ch') ==> do
            let s' = B.cons ch' s
                ms =
                  utok ch'
                    <> etok (liftChar toLower ch)
                    <> etok (liftChar toUpper ch)
            prs (char' ch) s' `shouldFailWith` err 0 ms
            prs' (char' ch) s' `failsLeaving` s'
    context "when stream is empty" $
      it "signals correct parse error" $
        property $ \ch -> do
          let ms =
                ueof <> etok (liftChar toLower ch) <> etok (liftChar toUpper ch)
          prs (char' ch) "" `shouldFailWith` err 0 ms

  describe "string'" $ do
    context "when stream is prefixed with given string" $
      it "parses the string" $
        property $ \str s ->
          forAll (fuzzyCase str) $ \str' -> do
            let s' = str' <> s
            prs (string' str) s' `shouldParse` str'
            prs' (string' str) s' `succeedsLeaving` s
    context "when stream is not prefixed with given string" $
      it "signals correct parse error" $
        property $ \(AB str) (AB s) ->
          not (str `isPrefixOfI` s) ==> do
            let us = B.take (B.length str) s
            prs (string' str) s `shouldFailWith` err 0 (utoks us <> etoks str)

----------------------------------------------------------------------------
-- Helpers

checkStrLit :: String -> ByteString -> Parser ByteString -> SpecWith ()
checkStrLit name ts p = do
  context ("when stream begins with " ++ name) $
    it ("parses the " ++ name) $
      property $ \s -> do
        let s' = ts <> s
        prs p s' `shouldParse` ts
        prs' p s' `succeedsLeaving` s
  context ("when stream does not begin with " ++ name) $
    it "signals correct parse error" $
      property $ \ch s ->
        ch /= B.head ts ==> do
          let s' = B.cons ch s
              us = B.take (B.length ts) s'
          prs p s' `shouldFailWith` err 0 (utoks us <> etoks ts)
          prs' p s' `failsLeaving` s'
  context "when stream is empty"
    $ it "signals correct parse error"
    $ prs p "" `shouldFailWith` err 0 (ueof <> etoks ts)

-- | Check that a parser of a class of bytes accepts exactly the bytes that
-- satisfy the predicate.
checkByteClass :: String -> (Word8 -> Bool) -> Parser Word8 -> Spec
checkByteClass name f p = do
  it "accepts exactly the bytes of the class" $
    forM_ [minBound .. maxBound] $ \w -> do
      let s = B.pack [w, w]
      if f w
        then prs' p s `succeedsLeaving` B.singleton w
        else prs p s `shouldFailWith` err 0 (utok w <> elabel name)
  context "when stream is empty"
    $ it "signals correct parse error"
    $ prs p "" `shouldFailWith` err 0 (ueof <> elabel name)

-- | Randomly change the case of bytes in the given string.
fuzzyCase :: ByteString -> Gen ByteString
fuzzyCase s = B.pack . zipWith f (B.unpack s) <$> vector (B.length s)
  where
    f w True =
      if isLower (toChar w) then liftChar toUpper w else liftChar toLower w
    f w False = w

-- | Whether the first string is a prefix of the second one, ignoring case.
isPrefixOfI :: ByteString -> ByteString -> Bool
isPrefixOfI x y =
  B.map (liftChar toLower) x `B.isPrefixOf` B.map (liftChar toLower) y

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

-- | 'Word8'-specialized version of 'Data.Char.isSpace'.
isSpace :: Word8 -> Bool
isSpace x
  | x >= 9 && x <= 13 = True
  | x == 32 = True
  | x == 160 = True
  | otherwise = False

-- | Like 'isSpace', but does not accept newlines and carriage returns.
isHSpace :: Word8 -> Bool
isHSpace x
  | x == 9 = True
  | x == 11 = True
  | x == 12 = True
  | x == 32 = True
  | x == 160 = True
  | otherwise = False

-- | Lift char transformation to byte transformation.
liftChar :: (Char -> Char) -> Word8 -> Word8
liftChar f x = (fromMaybe x . fromChar . f . toChar) x

-- | Compare two characters case-insensitively.
casei :: Word8 -> Word8 -> Bool
casei x y =
  x == liftChar toLower y
    || x == liftChar toUpper y
    || x == liftChar toTitle y
