{-# LANGUAGE OverloadedStrings #-}

module Bench.Char (benchmarks) where

import Data.Char (GeneralCategory (..))
import Data.Text qualified as T
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Char

-- | The parsers of "Text.Megaparsec.Char", each measured in a loop over
-- characters that it accepts.
benchmarks :: Group
benchmarks =
  group
    "char"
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
      accepting "upperChar" (skipMany upperChar) (sample "AZÀÞΓЖ"),
      accepting "lowerChar" (skipMany lowerChar) (sample "azàþγж"),
      accepting "letterChar" (skipMany letterChar) (sample "aZàЖ漢ㄱ"),
      accepting "alphaNumChar" (skipMany alphaNumChar) (sample "a1Z9ж٣"),
      accepting "printChar" (skipMany printChar) (sample "a !~é漢"),
      accepting "digitChar" (skipMany digitChar) (sample "0123456789"),
      accepting "binDigitChar" (skipMany binDigitChar) (sample "01"),
      accepting "octDigitChar" (skipMany octDigitChar) (sample "01234567"),
      accepting
        "hexDigitChar"
        (skipMany hexDigitChar)
        (sample "0123456789abcdefABCDEF"),
      accepting
        "markChar"
        (skipMany markChar)
        (sample "\x300\x301\x308\x93c\x20d0"),
      accepting "numberChar" (skipMany numberChar) (sample "09²¼Ⅻ٣"),
      accepting
        "punctuationChar"
        (skipMany punctuationChar)
        (sample "!\"#%&'()*,-./:;?@[\\]_{}¡§«»¿"),
      accepting "symbolChar" (skipMany symbolChar) (sample "$+<=>^`|~¢©¬®"),
      accepting
        "separatorChar"
        (skipMany separatorChar)
        (sample " \xa0\x2000\x2028\x2029\x3000"),
      accepting "asciiChar" (skipMany asciiChar) (sample "\0 a~\DEL"),
      accepting "latin1Char" (skipMany latin1Char) (sample "\0a\x80\xff"),
      accepting
        "charCategory"
        (skipMany (charCategory LowercaseLetter))
        (sample "azàþγж"),
      accepting "char" (skipMany (char 'a')) (sample "a"),
      accepting "char'" (skipMany (char' 'a')) (sample "aA"),
      accepting "string" (skipMany (string "abc")) (sample "abc"),
      accepting "string'" (skipMany (string' "abc")) (sample "abcABCaBc")
    ]
  where
    sample s = T.pack (repeated (10000 `quot` length s) s)
    a = single 'a'
    spaced = "a \t\n\r "
    hspaced = "a \t "
