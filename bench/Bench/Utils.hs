{-# LANGUAGE FlexibleContexts #-}

-- | Helpers shared by the benchmarks.
module Bench.Utils
  ( -- * Parsers
    Parser,
    ByteParser,
    accepting,
    accepting',
    rejecting,

    -- * Inputs
    repeated,
    document,
    lazyText,
    utf8,
    lazyBytes,
  )
where

import Control.DeepSeq
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Void
import Lynceus

import Text.Megaparsec

-- | The parser that most benchmarks measure.
type Parser = Parsec Void Text

-- | The parser that the benchmarks of bytes measure.
type ByteParser = Parsec Void B.ByteString

-- | Measure a parser that consumes the whole input.
accepting ::
  (Stream s, NFData a) =>
  -- | Name of the benchmark
  String ->
  -- | Parser to measure
  Parsec Void s a ->
  -- | Input
  s ->
  Bench
accepting = accepting'

-- | Like 'accepting', but for parsers with any custom error component.
accepting' ::
  (Ord e, Stream s, NFData a) =>
  -- | Name of the benchmark
  String ->
  -- | Parser to measure
  Parsec e s a ->
  -- | Input
  s ->
  Bench
accepting' name p = bench name . nf run
  where
    run s =
      case parse (p <* eof) "" s of
        Left _ -> error (name <> ": the parser fails")
        Right x -> x

-- | Measure a parser that fails, including the errors that it reports.
rejecting ::
  NFData (Token s) =>
  -- | Name of the benchmark
  String ->
  -- | Parser to measure
  Parsec Void s a ->
  -- | Input
  s ->
  Bench
rejecting name p = bench name . nf run
  where
    run s =
      case parse p "" s of
        Left bundle -> bundleErrors bundle
        Right _ -> error (name <> ": the parser succeeds")

-- | Repeat a sample the given number of times.
repeated :: Int -> String -> String
repeated n = concat . replicate n

-- | The given number of lines of code with tabs, wide characters, and
-- zero-width characters among them.
document :: Int -> String
document n = concat (take n (cycle samples))
  where
    samples =
      [ "module Main (main) where -- the entry point of the program\n",
        "\tmain = putStrLn \"Привет, мир!\" >> putStrLn \"こんにちは世界\"\n",
        "  where\n",
        "\tgo !n acc\t| n <= 0 = acc  -- e\769 and a\776 combine\n",
        "\t\t\t| otherwise = go (n - 1) (acc + n * n) -- 計算する\n",
        "\n",
        "data Shape = Circle Double | Rectangle Double Double\n",
        "emoji = \"\128512\128513 and \128640 fly\"\t-- wide characters\n"
      ]

-- | A lazy 'TL.Text' of many chunks, whose prime length makes what a
-- parser takes at once straddle them.
lazyText :: String -> TL.Text
lazyText = TL.fromChunks . T.chunksOf 1021 . T.pack

-- | Encode a 'String' with UTF-8.
utf8 :: String -> B.ByteString
utf8 = TE.encodeUtf8 . T.pack

-- | Like 'lazyText', but encoded with UTF-8.
lazyBytes :: String -> BL.ByteString
lazyBytes = TLE.encodeUtf8 . lazyText
