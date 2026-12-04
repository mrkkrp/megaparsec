{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

module Bench.Byte.Binary (benchmarks) where

import Control.DeepSeq
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Void
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Byte.Binary

-- | The parsers of "Text.Megaparsec.Byte.Binary", each measured on strict
-- and lazy bytes.
benchmarks :: Group
benchmarks =
  group "byte-binary" . concat $
    [ numbers "ByteString" (B.pack bytes),
      numbers "lazy ByteString" (chunked bytes)
    ]
  where
    bytes = take 8000 (cycle [0 .. 255])
    -- Numbers straddle chunks of a prime length.
    chunked = BL.fromChunks . fmap B.pack . chunksOf 1021
    chunksOf k xs
      | null xs = []
      | otherwise = let (y, ys) = splitAt k xs in y : chunksOf k ys

-- | Measure the parsers on a stream.
numbers ::
  forall s.
  (Stream s, BinaryChunk (Tokens s)) =>
  -- | Name of the stream
  String ->
  -- | Input
  s ->
  [Bench]
numbers name s =
  [ measured "word8" word8,
    measured "word16le" word16le,
    measured "word16be" word16be,
    measured "word32le" word32le,
    measured "word32be" word32be,
    measured "word64le" word64le,
    measured "word64be" word64be,
    measured "int8" int8,
    measured "int16le" int16le,
    measured "int16be" int16be,
    measured "int32le" int32le,
    measured "int32be" int32be,
    measured "int64le" int64le,
    measured "int64be" int64be
  ]
  where
    measured :: NFData a => String -> Parsec Void s a -> Bench
    measured what p = accepting (name <> " " <> what) (many p) s
{-# INLINE numbers #-}
