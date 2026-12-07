{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- |
-- Module      :  Test.Hspec.Megaparsec.Numbers
-- Copyright   :  © 2015–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Tests of the number parsers that the character and byte lexers share.
module Test.Hspec.Megaparsec.Numbers
  ( numberSpec,
  )
where

import Data.Char
  ( digitToInt,
    intToDigit,
    isDigit,
    isHexDigit,
    isOctDigit,
    toUpper,
  )
import Data.Proxy
import Data.Scientific (Scientific, fromFloatDigits)
import qualified Data.Scientific as Sci
import Data.String (IsString (..))
import Data.Void
import Numeric (showFFloatAlt, showHex, showInt, showIntAtBase, showOct)
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.AdHoc
  ( failsLeaving,
    shouldFailWith,
    shouldParse,
    succeedsLeaving,
  )
import Text.Megaparsec
import Text.Megaparsec.Error.Builder
import Text.Megaparsec.State (initialState)

-- | Tests of the number parsers of a lexer.
numberSpec ::
  forall s.
  ( VisualStream s,
    TraversableStream s,
    Tokens s ~ s,
    IsString s,
    Eq s,
    Show s,
    Arbitrary (Token s),
    Show (Token s)
  ) =>
  -- | Convert a 'Char' to a token
  (Char -> Token s) ->
  -- | Convert a token to a 'Char'
  (Token s -> Char) ->
  -- | @decimal@
  (forall a. Num a => Parsec Void s a) ->
  -- | @binary@
  (forall a. Num a => Parsec Void s a) ->
  -- | @octal@
  (forall a. Num a => Parsec Void s a) ->
  -- | @hexadecimal@
  (forall a. Num a => Parsec Void s a) ->
  -- | @scientific@
  Parsec Void s Scientific ->
  -- | @float@
  (forall a. RealFloat a => Parsec Void s a) ->
  -- | @signed (hidden space)@
  (forall a. Num a => Parsec Void s a -> Parsec Void s a) ->
  Spec
numberSpec
  tok
  fromTok
  decimal
  binary
  octal
  hexadecimal
  scientific
  float
  signed = do
    describe "decimal" $ do
      context "when stream begins with decimal digits" $
        it "they are parsed as an integer" $
          property $ \(NonNegative n) -> do
            let p = decimal @Integer
                s = fromString (showInt n "")
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` ""
      context "when the number has up to 100 digits" $
        it "parses it" $
          property $
            forAll (decimals 100) $ \ds -> do
              let p = decimal @Integer
                  s = fromString ds
              prs p s `shouldParse` digitsValue 10 ds
              prs' p s `succeedsLeaving` ""
      context "when parsing Float values (issue #479)" $
        it "maintains precision without accumulated floating-point errors" $ do
          let p = decimal @Float
              s = "655361200000"
          prs p s `shouldParse` fromIntegral (655361200000 :: Integer)
          prs' p s `succeedsLeaving` ""
      context "when stream does not begin with decimal digits" $
        it "signals correct parse error" $
          property $ \a as ->
            not (isDigit (fromTok a)) ==>
              prs (decimal @Integer) (toStream (a : as))
                `shouldFailWith` err 0 (utok a <> elabel "integer")
      context "when stream is empty"
        $ it "signals correct parse error"
        $ prs (decimal @Integer) ""
          `shouldFailWith` err 0 (ueof <> elabel "integer")

    describe "binary" $ do
      context "when stream begins with binary digits" $
        it "they are parsed as an integer" $
          property $ \(NonNegative n) -> do
            let p = binary @Integer
                s = fromString (showIntAtBase 2 intToDigit n "")
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` ""
      context "when the number has up to 100 digits" $
        it "parses it" $
          property $
            forAll (digitsOf 100 "01") $ \ds -> do
              let p = binary @Integer
                  s = fromString ds
              prs p s `shouldParse` digitsValue 2 ds
              prs' p s `succeedsLeaving` ""
      context "when stream does not begin with binary digits" $
        it "signals correct parse error" $
          property $ \a as ->
            fromTok a `notElem` ("01" :: String) ==>
              prs (binary @Integer) (toStream (a : as))
                `shouldFailWith` err 0 (utok a <> elabel "binary integer")
      context "when stream is empty"
        $ it "signals correct parse error"
        $ prs (binary @Integer) ""
          `shouldFailWith` err 0 (ueof <> elabel "binary integer")

    describe "octal" $ do
      context "when stream begins with octal digits" $
        it "they are parsed as an integer" $
          property $ \(NonNegative n) -> do
            let p = octal @Integer
                s = fromString (showOct n "")
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` ""
      context "when the number has up to 100 digits" $
        it "parses it" $
          property $
            forAll (digitsOf 100 "01234567") $ \ds -> do
              let p = octal @Integer
                  s = fromString ds
              prs p s `shouldParse` digitsValue 8 ds
              prs' p s `succeedsLeaving` ""
      context "when stream does not begin with octal digits" $
        it "signals correct parse error" $
          property $ \a as ->
            not (isOctDigit (fromTok a)) ==>
              prs (octal @Integer) (toStream (a : as))
                `shouldFailWith` err 0 (utok a <> elabel "octal integer")
      context "when stream is empty"
        $ it "signals correct parse error"
        $ prs (octal @Integer) ""
          `shouldFailWith` err 0 (ueof <> elabel "octal integer")

    describe "hexadecimal" $ do
      context "when stream begins with hexadecimal digits" $
        it "they are parsed as an integer" $
          property $ \(NonNegative n) -> do
            let p = hexadecimal @Integer
                s = fromString (showHex n "")
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` ""
      context "when stream begins with hexadecimal digits (uppercase)" $
        it "they are parsed as an integer" $
          property $ \(NonNegative n) -> do
            let p = hexadecimal @Integer
                s = fromString (toUpper <$> showHex n "")
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` ""
      context "when the number has up to 100 digits" $
        it "parses it" $
          property $
            forAll (digitsOf 100 "0123456789abcdefABCDEF") $ \ds -> do
              let p = hexadecimal @Integer
                  s = fromString ds
              prs p s `shouldParse` digitsValue 16 ds
              prs' p s `succeedsLeaving` ""
      context "when stream does not begin with hexadecimal digits" $
        it "signals correct parse error" $
          property $ \a as ->
            not (isHexDigit (fromTok a)) ==>
              prs (hexadecimal @Integer) (toStream (a : as))
                `shouldFailWith` err 0 (utok a <> elabel "hexadecimal integer")
      context "when stream is empty"
        $ it "signals correct parse error"
        $ prs (hexadecimal @Integer) ""
          `shouldFailWith` err 0 (ueof <> elabel "hexadecimal integer")

    describe "scientific" $ do
      context "when stream begins with a number" $
        it "parses it" $
          property $ \n' -> do
            let s =
                  fromString $
                    either
                      (show . getNonNegative)
                      (show . getNonNegative)
                      (n' :: Either (NonNegative Integer) (NonNegative Double))
            prs scientific s `shouldParse` case n' of
              Left x -> fromIntegral (getNonNegative x)
              Right x -> fromFloatDigits (getNonNegative x)
            prs' scientific s `succeedsLeaving` ""
      context "when both parts of the number have up to 100 digits" $
        it "parses it" $
          property $
            forAll (decimals 100) $ \i ->
              forAll (decimals 100) $ \f -> do
                let s = fromString (i ++ "." ++ f)
                prs scientific s
                  `shouldParse` Sci.scientific
                    (digitsValue 10 (i ++ f))
                    (negate (length f))
                prs' scientific s `succeedsLeaving` ""
      context "when fractional part is interrupted" $
        it "signals correct parse error" $
          property $ \(NonNegative n) -> do
            let p = scientific <* empty
                s = fromString (showFFloatAlt Nothing (n :: Double) "")
            prs p s
              `shouldFailWith` err
                (len s)
                (etok (tok 'E') <> etok (tok 'e') <> elabel "digit")
            prs' p s `failsLeaving` ""
      context "when whole part is followed by a dot without valid fractional part" $
        it "parsing of fractional part is backtracked correctly" $
          property $ \(NonNegative n) -> do
            let s = fromString (showInt (n :: Integer) ".err")
            prs scientific s `shouldParse` fromIntegral n
            prs' scientific s `succeedsLeaving` ".err"
      context "when number is followed by something starting with 'e'" $
        it "parsing of exponent part is backtracked correctly" $
          property $ \(NonNegative n) -> do
            let s = fromString (showFFloatAlt Nothing (n :: Double) "err!")
            prs scientific s `shouldParse` fromFloatDigits n
            prs' scientific s `succeedsLeaving` "err!"
      context "when stream is empty"
        $ it "signals correct parse error"
        $ prs scientific ""
          `shouldFailWith` err 0 (ueof <> elabel "digit")

    describe "float" $ do
      context "when stream begins with a float" $
        it "parses it" $
          property $ \(NonNegative n) -> do
            let p = float @Double
                s = fromString (show n)
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` ""
      context "when stream does not begin with a float" $
        it "signals correct parse error" $
          property $ \a as ->
            not (isDigit (fromTok a)) ==> do
              let p = float @Double
                  s = toStream (a : as)
              prs p s `shouldFailWith` err 0 (utok a <> elabel "digit")
              prs' p s `failsLeaving` s
      context "when stream begins with an integer (decimal)" $
        it "signals correct parse error" $
          property $ \(NonNegative n) -> do
            let p = float @Double
                s = fromString (show (n :: Integer))
            prs p s
              `shouldFailWith` err
                (len s)
                ( ueof
                    <> etok (tok '.')
                    <> etok (tok 'E')
                    <> etok (tok 'e')
                    <> elabel "digit"
                )
            prs' p s `failsLeaving` ""
      context "when number is followed by something starting with 'e'" $
        it "parsing of exponent part is backtracked correctly" $
          property $ \(NonNegative n) -> do
            let p = float @Double
                s = fromString (showFFloatAlt Nothing n "err!")
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` "err!"
      context "when stream is empty"
        $ it "signals correct parse error"
        $ prs (float @Double) ""
          `shouldFailWith` err 0 (ueof <> elabel "digit")
      context "when the number is close to the limits of exact arithmetic" $
        it "rounds it correctly" $
          property $
            forAll (decimals 10) $ \i ->
              forAll (decimals 10) $ \f ->
                forAll (chooseInt (-30, 30)) $ \e -> do
                  let s = i ++ "." ++ f ++ "e" ++ show e
                  prs (float @Double) (fromString s) `shouldParse` read s
                  prs (float @Float) (fromString s) `shouldParse` read s
      context "when there is float with just exponent" $
        it "parses it all right" $ do
          let p = float @Double
          prs p "123e3" `shouldParse` 123e3
          prs' p "123e3" `succeedsLeaving` ""
          prs p "123e+3" `shouldParse` 123e+3
          prs' p "123e+3" `succeedsLeaving` ""
          prs p "123e-3" `shouldParse` 123e-3
          prs' p "123e-3" `succeedsLeaving` ""

    describe "signed" $ do
      context "with integer" $
        it "parses signed integers" $
          property $ \n -> do
            let p = signed (decimal @Integer)
                s = fromString (show n)
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` ""
      context "with float" $
        it "parses signed floats" $
          property $ \n -> do
            let p = signed (float @Double)
                s = fromString (show n)
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` ""
      context "with scientific" $
        it "parses signed scientific numbers" $
          property $ \n -> do
            let s = fromString (either show show (n :: Either Integer Double))
            prs (signed scientific) s `shouldParse` case n of
              Left x -> fromIntegral x
              Right x -> fromFloatDigits x
      context "when number is prefixed with plus sign" $
        it "parses the number" $
          property $ \(NonNegative n) -> do
            let p = signed (decimal @Integer)
                s = fromString ('+' : show n)
            prs p s `shouldParse` n
            prs' p s `succeedsLeaving` ""
      context "when number is prefixed with white space" $
        it "signals correct parse error" $
          property $ \n -> do
            let p = signed (decimal @Integer)
                s = fromString (' ' : show (n :: Integer))
            prs p s
              `shouldFailWith` err
                0
                ( utok (tok ' ')
                    <> etok (tok '+')
                    <> etok (tok '-')
                    <> elabel "integer"
                )
            prs' p s `failsLeaving` s
      context "when there is white space between sign and digits" $
        it "parses it all right" $ do
          let p = signed (decimal @Integer)
              s = "- 123"
          prs p s `shouldParse` (-123)
          prs' p s `succeedsLeaving` ""
    where
      prs p = parse p ""
      prs' p = runParser' p . initialState ""
      toStream = tokensToChunk (Proxy :: Proxy s)
      len = chunkLength (Proxy :: Proxy s)
      decimals k = digitsOf k "0123456789"

-- | Between 1 and the given number of digits from the given alphabet,
-- often with leading zeros.
digitsOf :: Int -> String -> Gen String
digitsOf k alphabet = do
  n <- chooseInt (1, k)
  vectorOf n (elements alphabet)

-- | The value of the given digits in the given base.
digitsValue :: Integer -> String -> Integer
digitsValue base = foldl (\a c -> a * base + toInteger (digitToInt c)) 0
