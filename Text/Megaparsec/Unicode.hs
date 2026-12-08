{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE Safe #-}

-- |
-- Module      :  Text.Megaparsec.Unicode
-- Copyright   :  © 2024–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Utility functions for working with Unicode.
--
-- @since 9.7.0
module Text.Megaparsec.Unicode
  ( stringLength,
    charLength,
    isWideChar,
    isZeroWidthChar,
  )
where

import Data.Array (Array, bounds, elems, (!))
import qualified Data.Array.Unboxed as U
import Data.Bits (shiftL, shiftR)
import Data.Char (ord)

import Text.Megaparsec.Unicode.Tables

-- | Calculate the length of a string, taking into account the fact that
-- certain 'Char's may span more than 1 column.
--
-- @since 9.7.0
stringLength :: Traversable t => t Char -> Int
stringLength = sum . fmap charLength

-- | Return the length of an individual 'Char'.
--
-- @since 9.7.0
charLength :: Char -> Int
charLength ch
  | n < simpleCharLimit = if isSimpleZeroWidth n then 0 else 1
  | otherwise = widthValues U.! go lo0 hi0
  where
    n = ord ch
    b = n `shiftR` 8
    lo0 = blockFirstRun U.! b
    hi0 = blockFirstRun U.! (b + 1)
    -- The last run in [lo, hi] that starts at or before n.
    go !lo !hi
      | lo >= hi = lo
      | otherwise =
          let mid = (lo + hi + 1) `quot` 2
           in if widthStarts U.! mid <= n
                then go mid hi
                else go lo (mid - 1)
{-# INLINE charLength #-}

-- | Determine whether the given 'Char' is “wide”, that is, whether it spans
-- 2 columns instead of one.
--
-- @since 9.7.0
isWideChar :: Char -> Bool
isWideChar ch = n >= simpleCharLimit && inRanges wideCharRanges n
  where
    n = ord ch

-- | Determine whether the given 'Char' is “zero-width”, that is, whether it
-- has no visible representation and does not advance the cursor position.
-- This includes control characters and certain Unicode zero-width
-- characters.
--
-- @since 9.8.0
isZeroWidthChar :: Char -> Bool
isZeroWidthChar ch
  | n < simpleCharLimit = isSimpleZeroWidth n
  | otherwise = inRanges zeroWidthCharRanges n
  where
    n = ord ch

-- | Decide whether a code point below 'simpleCharLimit' is zero-width. Only
-- the control characters and the soft hyphen are; the generator checks that
-- this agrees with the data it produces.
isSimpleZeroWidth :: Int -> Bool
isSimpleZeroWidth n =
  n < 0x20 -- C0 control chars
    || (n >= 0x7f && n <= 0x9f) -- DEL and C1 control chars
    || n == 0xad -- soft hyphen
{-# INLINE isSimpleZeroWidth #-}

-- | Starts of the runs of code points of the same width.
widthStarts :: U.UArray Int Int
widthStarts = U.listArray (0, length widthRuns - 1) (fst <$> widthRuns)

-- | Widths of the runs in 'widthStarts'.
widthValues :: U.UArray Int Int
widthValues = U.listArray (0, length widthRuns - 1) (snd <$> widthRuns)

-- | For every block of 256 code points, the index of the last run that
-- starts at or before the start of the block.
blockFirstRun :: U.UArray Int Int
blockFirstRun =
  U.listArray (0, blocks) (go 0 (zip [0 ..] (fst <$> widthRuns)) [0 .. blocks])
  where
    blocks = 0x110000 `shiftR` 8
    go _ _ [] = []
    go cur rs bs@(blk : bs') =
      case rs of
        (i, start) : rs' | start <= blk `shiftL` 8 -> go i rs' bs
        _ -> cur : go cur rs bs'

-- | The runs of code points of the same width, in the order of their
-- starts.
widthRuns :: [(Int, Int)]
widthRuns =
  (0, 1) : go (merge (ranges 2 wideCharRanges) (ranges 0 zeroWidthCharRanges))
  where
    ranges w = fmap (\(a, b) -> (a, b, w)) . elems
    merge xs [] = xs
    merge [] ys = ys
    merge (x@(a, _, _) : xs) (y@(c, _, _) : ys)
      | a <= c = x : merge xs (y : ys)
      | otherwise = y : merge (x : xs) ys
    go [] = []
    go ((a, b, w) : rest) =
      (a, w) : case rest of
        (c, _, _) : _ | c == b + 1 -> go rest
        _ -> (b + 1, 1) : go rest

-- | Look up a code point in a sorted collection of ranges that neither
-- overlap nor touch.
inRanges :: Array Int (Int, Int) -> Int -> Bool
inRanges ranges n = go (bounds ranges)
  where
    go (lo, hi)
      | hi < lo = False
      | a <= n && n <= b = True
      | n < a = go (lo, pred mid)
      | otherwise = go (succ mid, hi)
      where
        mid = (lo + hi) `div` 2
        (a, b) = ranges ! mid
