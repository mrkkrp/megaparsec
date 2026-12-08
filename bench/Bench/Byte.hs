{-# LANGUAGE OverloadedStrings #-}

module Bench.Byte (benchmarks) where

import Data.ByteString.Char8 qualified as B8
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Byte

-- | The parsers of "Text.Megaparsec.Byte", each measured in a loop over
-- bytes that it accepts.
benchmarks :: Group
benchmarks =
  group
    "byte"
    [ accepting "newline" (skipMany newline) (sample "\n"),
      accepting "crlf" (skipMany crlf) (sample "\r\n"),
      accepting "eol" (skipMany eol) (sample "\n\r\n"),
      accepting "tab" (skipMany tab) (sample "\t"),
      accepting "space" (skipMany (a *> space)) (sample spaced),
      accepting "hspace" (skipMany (a *> hspace)) (sample hspaced),
      accepting "space1" (skipMany (a *> space1)) (sample spaced),
      accepting "hspace1" (skipMany (a *> hspace1)) (sample hspaced),
      accepting
        "controlChar"
        (skipMany controlChar)
        (sample "\0\1\t\n\27\127\128\159"),
      accepting "spaceChar" (skipMany spaceChar) (sample " \t\n\r\f\v\160"),
      accepting
        "upperChar"
        (skipMany upperChar)
        (sample (['A' .. 'Z'] <> ['\192' .. '\214'])),
      accepting
        "lowerChar"
        (skipMany lowerChar)
        (sample (['a' .. 'z'] <> ['\223' .. '\246'])),
      accepting
        "letterChar"
        (skipMany letterChar)
        (sample (['A' .. 'Z'] <> ['\223' .. '\246'])),
      accepting
        "alphaNumChar"
        (skipMany alphaNumChar)
        (sample (['0' .. '9'] <> ['a' .. 'z'] <> ['\192' .. '\214'])),
      accepting
        "printChar"
        (skipMany printChar)
        (sample ([' ' .. '~'] <> ['\161' .. '\172'] <> ['\174' .. '\255'])),
      accepting "digitChar" (skipMany digitChar) (sample "0123456789"),
      accepting "binDigitChar" (skipMany binDigitChar) (sample "01"),
      accepting "octDigitChar" (skipMany octDigitChar) (sample "01234567"),
      accepting
        "hexDigitChar"
        (skipMany hexDigitChar)
        (sample "0123456789abcdefABCDEF"),
      accepting "asciiChar" (skipMany asciiChar) (sample ['\0' .. '\127']),
      accepting "char" (skipMany (char 97)) (sample "a"),
      accepting "char'" (skipMany (char' 97)) (sample "aA"),
      accepting "string" (skipMany (string "abc")) (sample "abc"),
      accepting "string'" (skipMany (string' "abc")) (sample "abcABCaBc")
    ]
  where
    sample s = B8.pack (repeated (10000 `quot` length s) s)
    a = single 97
    spaced = "a \t\n\v\f\r\160"
    hspaced = "a \t\v\f\160"
