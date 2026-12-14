{-# LANGUAGE OverloadedStrings #-}

module Bench.Primitive (benchmarks) where

import Control.Monad
import Data.Char (isDigit, isLetter)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as E
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Internal

-- | The methods of 'MonadParsec' as 'ParsecT' implements them, measured in
-- loops along each of the ways in which they return: succeeding with and
-- without consuming input, failing after the inner parser consumes input,
-- and failing with an error that is discarded or reported.
benchmarks :: Group
benchmarks =
  group
    "primitive"
    [ accepting "parseError" (many (parseError failed <|> anySingle)) as,
      accepting "label" (many (label "a" anySingle)) as,
      accepting
        "label empty"
        (skipCount n (label "a" (optional a)))
        T.empty,
      accepting "label failure" (many (label "b" b <|> anySingle)) as,
      accepting
        "label error"
        ( count n $
            (,)
              <$> observing (label "b" b)
              <*> observing (label "c" (fail "c" :: Parser ()))
              <* anySingle
        )
        as,
      accepting "hidden" (many (hidden anySingle)) as,
      accepting
        "hints"
        ( count 1000 $
            (,,,,)
              <$> observing (many a *> b)
              <*> observing (optional (try (single 'c' *> single 'x')) *> b)
              <*> observing (optional (fail "x" :: Parser ()) *> b)
              <*> observing (label "x" (optional (single 'x')) *> b)
              <* anySingle
              <*> observing (hidden (many a) *> b)
              <* anySingle
        )
        (T.replicate 1000 "aacaac"),
      accepting "try" (many (try anySingle)) as,
      accepting "try consumed" (many (try ab <|> anySingle)) as,
      accepting "lookAhead" (many (lookAhead anySingle *> anySingle)) as,
      accepting "notFollowedBy" (many (notFollowedBy b *> anySingle)) as,
      accepting
        "notFollowedBy consumed"
        (many (notFollowedBy ab *> anySingle))
        as,
      accepting
        "notFollowedBy failure"
        (skipCount n (notFollowedBy anySingle <|> void anySingle))
        as,
      accepting
        "notFollowedBy error"
        ( (,)
            <$> count n (observing (notFollowedBy anySingle) <* anySingle)
            <*> count n (observing (notFollowedBy eof))
        )
        as,
      accepting
        "withRecovery"
        (many (withRecovery (const anySingle) anySingle))
        as,
      accepting
        "withRecovery failure"
        (many (withRecovery (const anySingle) b))
        as,
      accepting
        "withRecovery consumed"
        (many (withRecovery (const anySingle) ab))
        as,
      accepting
        "withRecovery error"
        ( count 1000 $
            (,,,)
              <$> observing (withRecovery (const b) ab)
              <*> observing (withRecovery (const ab) ab)
              <*> observing (withRecovery (const ab) b)
              <*> withRecovery (const (pure 'r')) ab
        )
        (T.replicate 3000 "a"),
      accepting "observing" (count n (observing anySingle)) as,
      accepting "observing failure" (many (observing b *> anySingle)) as,
      accepting
        "observing consumed"
        (count (n `quot` 2) (observing ab <* anySingle))
        as,
      accepting "eof" (skipCount n eof) T.empty,
      accepting "eof failure" (skipCount n (optional eof) *> anySingle) one,
      accepting "eof error" (count n (observing eof <* anySingle)) as,
      accepting "token" (many (token (matching 'a') E.empty)) as,
      accepting
        "token failure"
        (many (token (matching 'b') E.empty <|> anySingle))
        as,
      accepting
        "token error"
        ( (,)
            <$> count n (observing (token (matching 'b') ps) <* anySingle)
            <*> count n (observing (token (matching 'a') ps))
        )
        as,
      accepting "tokens" (many abcd) abcds,
      accepting "tokens failure" (many (abce <|> abcd)) abcds,
      accepting
        "tokens error"
        ( (,)
            <$> count (n `quot` 4) (observing abce <* abcd)
            <*> count (n `quot` 4) (observing abcd)
        )
        abcds,
      accepting "takeWhileP" (many (letters Nothing <* single ' ')) words',
      accepting
        "takeWhileP label"
        (many (letters (Just "letter") <* single ' '))
        words',
      accepting
        "takeWhileP empty"
        (skipCount n (takeWhileP Nothing isDigit))
        T.empty,
      accepting
        "takeWhile1P"
        (many (letters1 Nothing <* single ' '))
        words',
      accepting
        "takeWhile1P label"
        (many (letters1 (Just "letter") <* single ' '))
        words',
      accepting
        "takeWhile1P failure"
        (many ((digits1 Nothing <|> letters1 Nothing) <* single ' '))
        words',
      accepting
        "takeWhile1P error"
        ( (,)
            <$> count n (observing (digits1 (Just "digit")) <* anySingle)
            <*> count n (observing (digits1 Nothing))
        )
        as,
      accepting "takeP" (many (takeP Nothing 4)) abcds,
      accepting
        "takeP failure"
        (skipCount n (optional (takeP Nothing 2)) *> anySingle)
        one,
      accepting
        "takeP error"
        ( (,)
            <$> count n (observing (takeP (Just "two") 2))
            <* anySingle
            <*> count n (observing (takeP Nothing 2))
        )
        one,
      accepting "getParserState" (skipCount n getParserState) T.empty,
      accepting
        "updateParserState"
        (skipCount n (updateParserState id))
        T.empty,
      accepting "mkParsec" (many (mkParsec next)) as
    ]
  where
    n = 10000
    one = T.singleton 'a'
    as = T.replicate n one
    abcds = T.replicate (n `quot` 4) "abcd"
    words' = T.replicate (n `quot` 8) "abcdefg "
    a = single 'a'
    b = single 'b'
    ab = a *> b
    abcd = tokens (==) "abcd"
    abce = tokens (==) "abce"
    letters l = takeWhileP l isLetter
    letters1 l = takeWhile1P l isLetter
    digits1 l = takeWhile1P l isDigit
    failed :: ParseError Text Void
    failed = TrivialError 0 Nothing E.empty
    matching x c = if c == x then Just c else Nothing
    ps = E.singleton (Tokens ('b' :| []))

-- | Take one token, the way the primitives do, from outside of 'ParsecT'.
next :: State Text Void -> Reply Void Text Char
next s@(State input o pst de _) =
  case T.uncons input of
    Nothing ->
      Reply s NotConsumed (Error (TrivialError o (Just EndOfInput) E.empty))
    Just (c, cs) ->
      Reply (State cs (o + 1) pst de E.empty) Consumed (OK c)
