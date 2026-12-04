{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

module Bench.Error (benchmarks) where

import Control.DeepSeq
import Data.Char (ord)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Proxy
import qualified Data.Set as E
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.State (initialPosState)

-- | The functions of "Text.Megaparsec.Error", with the instances of
-- 'VisualStream' and 'TraversableStream' that rendering of errors relies
-- on.
benchmarks :: Group
benchmarks =
  group
    "error"
    [ rendering "String" id id,
      rendering "Text" T.pack id,
      rendering "lazy Text" lazyText id,
      rendering "ByteString" utf8 byte,
      rendering "lazy ByteString" lazyBytes byte,
      bench
        "errorBundlePretty fancy"
        (nf (errorBundlePretty . bundle fancy) text),
      bench
        "errorBundlePrettyWith"
        (nf (errorBundlePrettyWith (\_ pos _ -> show pos) . trivials) text),
      bench
        "errorBundlePrettyForGhcPreProcessors"
        (nf (errorBundlePrettyForGhcPreProcessors . trivials) text),
      bench "parseErrorPretty" (nf (fmap parseErrorPretty) errors),
      bench "parseErrorTextPretty" (nf (fmap parseErrorTextPretty) errors),
      bench
        "showErrorItem"
        (nf (fmap (showErrorItem (Proxy :: Proxy String))) items),
      bench
        "attachSourcePos"
        (nf (fst . attachSourcePos id offsets . initialPosState "") text),
      bench "mergeError" (nf (fmap (uncurry (<>))) merged),
      bench
        "mapParseError"
        (nf (fmap (mapParseError (\(Custom x) -> Custom (x + 1)))) errors),
      bench "setErrorOffset" (nf (fmap (setErrorOffset 0)) errors),
      bench "sourcePosPretty" (nf (fmap sourcePosPretty) positions)
    ]
  where
    byte = fromIntegral . ord
    text = T.pack (document 500)
    trivials :: Text -> ParseErrorBundle Text Void
    trivials = bundle (trivial id)
    errors =
      concat [[trivial id i, fancy i] | i <- [0 .. 499]] ::
        [ParseError String Custom]
    items = take 1000 (cycle (E.toList (expected id)))
    offsets = [0, 29 .. 29999]
    merged = [(x, y) | o <- [0, 3 .. 2997], x <- merging o, y <- merging o]
    positions =
      [ SourcePos "Main.hs" (mkPos l) (mkPos c)
      | l <- [1 .. 100],
        c <- [1 .. 100]
      ]

-- | Measure 'errorBundlePretty' of trivial errors on a stream.
rendering ::
  forall s.
  (VisualStream s, TraversableStream s) =>
  -- | Name of the stream
  String ->
  -- | How to make a stream
  (String -> s) ->
  -- | How to make a token of an ASCII character
  (Char -> Token s) ->
  Bench
rendering name make token' =
  bench
    ("errorBundlePretty " <> name)
    ( nf
        ( errorBundlePretty
            . bundle (trivial token' :: Int -> ParseError s Void)
        )
        s
    )
  where
    s = make (document 500)
{-# INLINE rendering #-}

-- | A bundle of errors on a stream, in pairs close to each other.
bundle :: (Int -> ParseError s e) -> s -> ParseErrorBundle s e
bundle f s =
  ParseErrorBundle
    { bundleErrors =
        NE.fromList
          [ setErrorOffset o (f i)
          | (i, l) <- zip [0 ..] [7, 307 .. 29707],
            o <- [l, l + 20]
          ],
      bundlePosState = initialPosState "" s
    }

-- | A trivial error of one of four shapes: with an unexpected chunk, the
-- end of input, or nothing, and with or without expected items.
trivial :: Ord (Token s) => (Char -> Token s) -> Int -> ParseError s e
trivial token' i =
  case i `rem` 4 of
    0 -> TrivialError i (Just chunk') (expected token')
    1 -> TrivialError i Nothing (expected token')
    2 -> TrivialError i (Just EndOfInput) (expected token')
    _ -> TrivialError i (Just chunk') E.empty
  where
    chunk' = Tokens (token' <$> 'a' :| "\tb")

-- | Expected items of every kind.
expected :: Ord t => (Char -> t) -> E.Set (ErrorItem t)
expected token' =
  E.fromList
    [ Tokens (token' '\n' :| []),
      Tokens (token' ' ' :| []),
      Tokens (token' <$> 'e' :| "lse"),
      Tokens (token' <$> '\r' :| "\n"),
      Label ('i' :| "dentifier"),
      EndOfInput
    ]

-- | A custom error component.
newtype Custom = Custom Int
  deriving (Eq, Ord)

instance NFData Custom where
  rnf (Custom x) = rnf x

instance ShowErrorComponent Custom where
  showErrorComponent (Custom x) = "custom error " <> show x
  errorComponentLen (Custom x) = x `rem` 3 + 1

-- | A fancy error with components of every kind.
fancy :: Int -> ParseError s Custom
fancy i =
  FancyError i . E.fromList $
    [ ErrorFail "something went wrong",
      ErrorIndentation (toEnum (i `rem` 3)) pos1 (mkPos 4),
      ErrorCustom (Custom i)
    ]

-- | Errors that, merged in pairs, take every path through 'mergeError'.
merging :: Int -> [ParseError String Void]
merging o =
  [ TrivialError o Nothing (E.singleton EndOfInput),
    TrivialError o (Just (Tokens ('a' :| []))) E.empty,
    TrivialError (o + 1) (Just EndOfInput) (E.singleton (Tokens b)),
    FancyError o (E.singleton (ErrorFail "c")),
    FancyError (o + 1) (E.singleton (ErrorFail "d"))
  ]
  where
    b = 'b' :| ""
