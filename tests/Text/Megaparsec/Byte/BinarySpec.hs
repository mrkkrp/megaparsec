{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module Text.Megaparsec.Byte.BinarySpec (spec) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Void
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.AdHoc (shouldFailWith, shouldParse)
import Text.Megaparsec
import Text.Megaparsec.Byte.Binary
import Text.Megaparsec.Error.Builder

spec :: Spec
spec = do
  describe "word8" $
    testParser word8 BB.word8 1 "8 bit word"
  describe "word16le" $
    testParser word16le BB.word16LE 2 "little-endian 16 bit word"
  describe "word16be" $
    testParser word16be BB.word16BE 2 "big-endian 16 bit word"
  describe "word32le" $
    testParser word32le BB.word32LE 4 "little-endian 32 bit word"
  describe "word32be" $
    testParser word32be BB.word32BE 4 "big-endian 32 bit word"
  describe "word64le" $
    testParser word64le BB.word64LE 8 "little-endian 64 bit word"
  describe "word64be" $
    testParser word64be BB.word64BE 8 "big-endian 64 bit word"
  describe "int8" $
    testParser int8 BB.int8 1 "8 bit int"
  describe "int16le" $
    testParser int16le BB.int16LE 2 "little-endian 16 bit int"
  describe "int16be" $
    testParser int16be BB.int16BE 2 "big-endian 16 bit int"
  describe "int32le" $ do
    testParser int32le BB.int32LE 4 "little-endian 32 bit int"
  describe "int32be" $ do
    testParser int32be BB.int32BE 4 "big-endian 32 bit int"
  describe "int64le" $ do
    testParser int64le BB.int64LE 8 "little-endian 64 bit int"
  describe "int64be" $ do
    testParser int64be BB.int64BE 8 "big-endian 64 bit int"

----------------------------------------------------------------------------
-- Helpers

-- | Test a binary parser.
testParser ::
  (Arbitrary a, Show a, Eq a) =>
  -- | The parser to test
  (forall s. (Stream s, BinaryChunk (Tokens s)) => Parsec Void s a) ->
  -- | Builder for the values that the parser consumes
  (a -> BB.Builder) ->
  -- | Number of bytes that the parser consumes
  Int ->
  -- | Label of the parser
  String ->
  SpecWith ()
testParser parser serializer size lbl = do
  it "works with strict ByteString" $
    property $ \x -> do
      let rendered = (BL.toStrict . BB.toLazyByteString . serializer) x
      parse (parser <* eof) "" rendered `shouldParse` x
  it "works with lazy ByteString" $
    property $ \x -> do
      let rendered = (BB.toLazyByteString . serializer) x
      parse (parser <* eof) "" rendered `shouldParse` x
  it "fails on shorter input" $
    property $ \x -> forAll (choose (0, size - 1)) $ \n -> do
      let rendered = (BL.toStrict . BB.toLazyByteString . serializer) x
      parse parser "" (B.take n rendered)
        `shouldFailWith` err n (ueof <> elabel lbl)
