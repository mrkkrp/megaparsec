{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
-- Module      :  Text.Megaparsec.Error
-- Copyright   :  © 2015–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Parse errors. Megaparsec supports typed errors, which gives a lot of
-- flexibility in describing what exactly went wrong as well as a way to
-- return arbitrary data in case of failure.
--
-- You probably do not want to import this module directly because
-- "Text.Megaparsec" re-exports it anyway.
module Text.Megaparsec.Error
  ( -- * Parse error type
    ErrorItem (..),
    Polarity (..),
    ErrorIndentation (..),
    ErrorFancy (..),
    ParseError (..),
    mapParseError,
    errorOffset,
    setErrorOffset,
    ParseErrorBundle (..),
    attachSourcePos,

    -- * Pretty-printing
    ShowErrorComponent (..),
    errorBundlePretty,
    errorBundlePrettyForGhcPreProcessors,
    errorBundlePrettyWith,
    parseErrorPretty,
    parseErrorTextPretty,
    showErrorItem,
  )
where

import Control.DeepSeq
import Control.Exception
import Control.Monad.State.Strict
import Data.Data
  ( Constr,
    Data (..),
    DataType,
    Fixity (Prefix),
    constrIndex,
    mkConstr,
    mkDataType,
  )
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as E
import Data.Typeable (Typeable)
import Data.Void
import GHC.Generics (Generic)

import Text.Megaparsec.Pos
import Text.Megaparsec.Stream
import Text.Megaparsec.Unicode qualified as Unicode

----------------------------------------------------------------------------
-- Parse error type

-- | An expected or unexpected item of a 'ParseError', indexed by its
-- 'Polarity' and parametrized over the token type @t@.
--
-- The 'Polarity' index was added in version /10.0.0/.
--
-- @since 5.0.0
data ErrorItem (p :: Polarity) t where
  -- | Non-empty stream of tokens
  Tokens :: NonEmpty t -> ErrorItem p t
  -- | Label (cannot be empty)
  Label :: NonEmpty Char -> ErrorItem p t
  -- | End of input
  EndOfInput :: ErrorItem p t
  -- | Indentation that the next token should have
  --
  -- @since 10.0.0
  Indentation :: ErrorIndentation -> ErrorItem 'Expected t

deriving instance Show t => Show (ErrorItem p t)

deriving instance Eq t => Eq (ErrorItem p t)

deriving instance Ord t => Ord (ErrorItem p t)

deriving instance Data t => Data (ErrorItem 'Expected t)

-- | Written by hand because the derived 'gunfold' would construct
-- 'Indentation', which is not an unexpected item.
instance Data t => Data (ErrorItem 'Unexpected t) where
  gfoldl k z = \case
    Tokens ts -> z Tokens `k` ts
    Label l -> z Label `k` l
    EndOfInput -> z EndOfInput
  gunfold k z c =
    case constrIndex c of
      1 -> k (z Tokens)
      2 -> k (z Label)
      _ -> z EndOfInput
  toConstr = \case
    Tokens _ -> tokensConstr
    Label _ -> labelConstr
    EndOfInput -> endOfInputConstr
  dataTypeOf _ = unexpectedItemDataType

-- | 'DataType' of unexpected items.
unexpectedItemDataType :: DataType
unexpectedItemDataType =
  mkDataType
    "Text.Megaparsec.Error.ErrorItem"
    [tokensConstr, labelConstr, endOfInputConstr]

-- | 'Constr' of 'Tokens' for unexpected items.
tokensConstr :: Constr
tokensConstr = mkConstr unexpectedItemDataType "Tokens" [] Prefix

-- | 'Constr' of 'Label' for unexpected items.
labelConstr :: Constr
labelConstr = mkConstr unexpectedItemDataType "Label" [] Prefix

-- | 'Constr' of 'EndOfInput' for unexpected items.
endOfInputConstr :: Constr
endOfInputConstr = mkConstr unexpectedItemDataType "EndOfInput" [] Prefix

instance Functor (ErrorItem p) where
  fmap f = \case
    Tokens ts -> Tokens (fmap f ts)
    Label l -> Label l
    EndOfInput -> EndOfInput
    Indentation i -> Indentation i

instance NFData t => NFData (ErrorItem p t) where
  rnf = \case
    Tokens ts -> rnf ts
    Label l -> rnf l
    EndOfInput -> ()
    Indentation i -> rnf i

-- | Whether an item of a 'ParseError' is expected or unexpected.
--
-- @since 10.0.0
data Polarity = Expected | Unexpected
  deriving (Show, Eq, Ord, Data, Generic)

-- | An indentation that a token is expected to have.
--
-- @since 10.0.0
data ErrorIndentation
  = -- | A column greater than the given one
    IndentationGreaterThan Pos
  | -- | The given column
    IndentationEqualTo Pos
  deriving (Show, Eq, Ord, Data, Generic)

instance NFData ErrorIndentation

-- | Additional error data, extendable by the user. When no custom data is
-- necessary, the type is typically indexed by 'Void' to “cancel” the
-- 'ErrorCustom' constructor.
--
-- @since 6.0.0
data ErrorFancy e
  = -- | 'fail' has been used in the parser monad
    ErrorFail String
  | -- | Custom error data
    ErrorCustom e
  deriving (Show, Read, Eq, Ord, Data, Generic, Functor)

instance NFData a => NFData (ErrorFancy a) where
  rnf (ErrorFail str) = rnf str
  rnf (ErrorCustom a) = rnf a

-- | @'ParseError' s e@ represents a parse error parametrized over the
-- stream type @s@ and the custom data @e@.
--
-- 'Semigroup' and 'Monoid' instances of the data type allow us to merge
-- parse errors from different branches of parsing. When merging two
-- 'ParseError's, the longest match is preferred; if positions are the same,
-- custom data sets and collections of message items are combined. Note that
-- fancy errors take precedence over trivial errors in merging.
--
-- @since 7.0.0
data ParseError s e
  = -- | Trivial errors, generated by the Megaparsec's machinery. The data
    -- constructor includes the offset of error, unexpected item (if any),
    -- and expected items.
    --
    -- The types of the second and third arguments were changed in version
    -- /10.0.0/.
    TrivialError
      Int
      (Maybe (ErrorItem 'Unexpected (Token s)))
      (Set (ErrorItem 'Expected (Token s)))
  | -- | Fancy, custom errors.
    --
    -- The type of the first argument was changed in version /7.0.0/.
    FancyError Int (Set (ErrorFancy e))
  deriving (Generic)

deriving instance
  ( Show (Token s),
    Show e
  ) =>
  Show (ParseError s e)

deriving instance
  ( Eq (Token s),
    Eq e
  ) =>
  Eq (ParseError s e)

deriving instance
  ( Data s,
    Data (Token s),
    Ord (Token s),
    Data e,
    Ord e
  ) =>
  Data (ParseError s e)

instance
  ( NFData (Token s),
    NFData e
  ) =>
  NFData (ParseError s e)

instance (Stream s, Ord e) => Semigroup (ParseError s e) where
  (<>) = mergeError
  {-# INLINE (<>) #-}

instance (Stream s, Ord e) => Monoid (ParseError s e) where
  mempty = TrivialError 0 Nothing E.empty
  mappend = (<>)
  {-# INLINE mappend #-}

instance
  ( Show (Token s),
    Show e,
    ShowErrorComponent e,
    VisualStream s,
    Typeable s,
    Typeable e
  ) =>
  Exception (ParseError s e)
  where
  displayException = parseErrorPretty

-- | Modify the custom data component in a parse error. This could be done
-- via 'fmap' if not for the 'Ord' constraint.
--
-- @since 7.0.0
mapParseError ::
  Ord e' =>
  (e -> e') ->
  ParseError s e ->
  ParseError s e'
mapParseError _ (TrivialError o u p) = TrivialError o u p
mapParseError f (FancyError o x) = FancyError o (E.map (fmap f) x)

-- | Get the offset of a 'ParseError'.
--
-- @since 7.0.0
errorOffset :: ParseError s e -> Int
errorOffset (TrivialError o _ _) = o
errorOffset (FancyError o _) = o

-- | Set the offset of a 'ParseError'.
--
-- @since 8.0.0
setErrorOffset :: Int -> ParseError s e -> ParseError s e
setErrorOffset o (TrivialError _ u p) = TrivialError o u p
setErrorOffset o (FancyError _ x) = FancyError o x

-- | Merge two error data structures into one, joining their collections of
-- message items and preferring the longest match. In other words, the
-- earlier error message is discarded. This may seem counter-intuitive, but
-- 'mergeError' is only used to merge error messages of alternative branches
-- of parsing, and in this case the longest match should be preferred.
mergeError ::
  (Stream s, Ord e) =>
  ParseError s e ->
  ParseError s e ->
  ParseError s e
mergeError e1 e2 =
  case errorOffset e1 `compare` errorOffset e2 of
    LT -> e2
    EQ ->
      case (e1, e2) of
        (TrivialError s1 u1 p1, TrivialError _ u2 p2) ->
          TrivialError s1 (n u1 u2) (E.union p1 p2)
        (FancyError{}, TrivialError{}) -> e1
        (TrivialError{}, FancyError{}) -> e2
        (FancyError s1 x1, FancyError _ x2) ->
          FancyError s1 (E.union x1 x2)
    GT -> e1
  where
    -- NOTE The logic behind this merging is that since we only combine
    -- parse errors that happen at exactly the same position, all the
    -- unexpected items will be prefixes of input stream at that position or
    -- labels referring to the same thing. Our aim here is to choose the
    -- longest prefix (merging with labels and end of input is somewhat
    -- arbitrary, but is necessary because otherwise we can't make
    -- ParseError lawful Monoid and have nice parse errors at the same
    -- time).
    n Nothing Nothing = Nothing
    n (Just x) Nothing = Just x
    n Nothing (Just y) = Just y
    n (Just x) (Just y) = Just (max x y)
{-# INLINE mergeError #-}

-- | A non-empty collection of 'ParseError's equipped with a 'PosState' that
-- allows us to pretty-print the errors efficiently and correctly.
--
-- @since 7.0.0
data ParseErrorBundle s e = ParseErrorBundle
  { -- | A collection of 'ParseError's that is sorted by parse error offsets
    bundleErrors :: NonEmpty (ParseError s e),
    -- | The state that is used for line\/column calculation
    bundlePosState :: PosState s
  }
  deriving (Generic)

deriving instance
  ( Show s,
    Show (Token s),
    Show e
  ) =>
  Show (ParseErrorBundle s e)

deriving instance
  ( Eq s,
    Eq (Token s),
    Eq e
  ) =>
  Eq (ParseErrorBundle s e)

deriving instance
  ( Data s,
    Data (Token s),
    Ord (Token s),
    Data e,
    Ord e
  ) =>
  Data (ParseErrorBundle s e)

instance
  ( NFData s,
    NFData (Token s),
    NFData e
  ) =>
  NFData (ParseErrorBundle s e)

instance
  ( Show s,
    Show (Token s),
    Show e,
    ShowErrorComponent e,
    VisualStream s,
    TraversableStream s,
    Typeable s,
    Typeable e
  ) =>
  Exception (ParseErrorBundle s e)
  where
  displayException = errorBundlePretty

-- | Attach 'SourcePos'es to items in a 'Traversable' container given that
-- there is a projection allowing us to get an offset per item.
--
-- Items must be in ascending order with respect to their offsets.
--
-- @since 7.0.0
attachSourcePos ::
  (Traversable t, TraversableStream s) =>
  -- | How to project offset from an item (e.g. 'errorOffset')
  (a -> Int) ->
  -- | The collection of items
  t a ->
  -- | Initial 'PosState'
  PosState s ->
  -- | The collection with 'SourcePos'es added and the final 'PosState'
  (t (a, SourcePos), PosState s)
attachSourcePos projectOffset xs = runState (traverse f xs)
  where
    f a = do
      pst <- get
      let pst' = reachOffsetNoLine (projectOffset a) pst
      put pst'
      return (a, pstateSourcePos pst')
{-# INLINEABLE attachSourcePos #-}

----------------------------------------------------------------------------
-- Pretty-printing

-- | The type class defines how to print a custom component of 'ParseError'.
--
-- @since 5.0.0
class Ord a => ShowErrorComponent a where
  -- | Pretty-print a component of 'ParseError'.
  showErrorComponent :: a -> String

  -- | Length of the error component in tokens, used for highlighting
  -- parse errors in the input string.
  --
  -- @since 7.0.0
  errorComponentLen :: a -> Int
  errorComponentLen _ = 1

instance ShowErrorComponent Void where
  showErrorComponent = absurd

-- | Pretty-print a 'ParseErrorBundle'. All 'ParseError's in the bundle will
-- be pretty-printed in order, by applying a provided format function, with
-- a single pass over the input stream.
--
-- @since 9.7.0
errorBundlePrettyWith ::
  forall s e.
  TraversableStream s =>
  -- | Format function for a single 'ParseError'
  (Maybe String -> SourcePos -> ParseError s e -> String) ->
  -- | Parse error bundle to display
  ParseErrorBundle s e ->
  -- | Textual rendition of the bundle
  String
errorBundlePrettyWith format =
  errorBundleShows (\msline epos _ e -> showString (format msline epos e))

-- | Pretty-print a 'ParseErrorBundle'. All 'ParseError's in the bundle will
-- be pretty-printed in order together with the corresponding offending
-- lines by doing a single pass over the input stream. The rendered 'String'
-- always ends with a newline.
--
-- @since 7.0.0
errorBundlePretty ::
  forall s e.
  ( VisualStream s,
    TraversableStream s,
    ShowErrorComponent e
  ) =>
  -- | Parse error bundle to display
  ParseErrorBundle s e ->
  -- | Textual rendition of the bundle
  String
errorBundlePretty = drop 1 . errorBundleShows format
  where
    format ::
      Maybe String ->
      SourcePos ->
      (Int -> Int) ->
      ParseError s e ->
      ShowS
    format msline epos columns e =
      showChar '\n'
        . showString (sourcePosPretty epos)
        . showString ":\n"
        . offendingLine
        . parseErrorTextShows e
      where
        offendingLine =
          case msline of
            Nothing -> id
            Just sline ->
              let rpadding = replicate rpshift ' '
                  pointerLen = max 1 (min elen (slineLen - rpshift + 1))
                  pointer = replicate pointerLen '^'
                  lineNumber = (show . unPos . sourceLine) epos
                  padding = replicate (length lineNumber + 1) ' '
                  rpshift = unPos (sourceColumn epos) - 1
                  slineLen = Unicode.stringLength sline
               in showString padding
                    . showString "|\n"
                    . showString lineNumber
                    . showString " | "
                    . showString sline
                    . showChar '\n'
                    . showString padding
                    . showString "| "
                    . showString rpadding
                    . showString pointer
                    . showChar '\n'
        elen =
          case e of
            TrivialError _ (Just (Tokens ts)) _ -> columns (NE.length ts)
            TrivialError{} -> 1
            FancyError _ xs ->
              columns (E.foldl' (\a b -> max a (errorFancyLength b)) 1 xs)

-- | Pretty-print a 'ParseErrorBundle'. All 'ParseError's in the bundle will
-- be pretty-printed in order by doing a single pass over the input stream.
--
-- The rendered format is suitable for custom GHC pre-processors (as can be
-- specified with -F -pgmF). The rendered 'String' always ends with a
-- newline.
--
-- @since 9.7.0
errorBundlePrettyForGhcPreProcessors ::
  forall s e.
  ( VisualStream s,
    TraversableStream s,
    ShowErrorComponent e
  ) =>
  -- | Parse error bundle to display
  ParseErrorBundle s e ->
  -- | Textual rendition of the bundle
  String
errorBundlePrettyForGhcPreProcessors = errorBundleShows format
  where
    format ::
      Maybe String ->
      SourcePos ->
      (Int -> Int) ->
      ParseError s e ->
      ShowS
    format _msline epos _columns e =
      showString (sourcePosPretty epos)
        . showChar ':'
        . foldr
          (\l k -> showChar ' ' . showString l . showChar '\n' . k)
          id
          (lines (parseErrorTextPretty e))

-- | Pretty-print a 'ParseError'. The rendered 'String' always ends with a
-- newline.
--
-- @since 5.0.0
parseErrorPretty ::
  (VisualStream s, ShowErrorComponent e) =>
  -- | Parse error to render
  ParseError s e ->
  -- | Result of rendering
  String
parseErrorPretty e =
  showString "offset="
    . shows (errorOffset e)
    . showString ":\n"
    . parseErrorTextShows e
    $ ""

-- | Pretty-print a textual part of a 'ParseError', that is, everything
-- except for its position. The rendered 'String' always ends with a
-- newline.
--
-- @since 5.1.0
parseErrorTextPretty ::
  forall s e.
  (VisualStream s, ShowErrorComponent e) =>
  -- | Parse error to render
  ParseError s e ->
  -- | Result of rendering
  String
parseErrorTextPretty e = parseErrorTextShows e ""

----------------------------------------------------------------------------
-- Helpers

-- | Like 'errorBundlePrettyWith', but with a format function that returns
-- 'ShowS' and also receives a function that gives the number of columns
-- that a given number of tokens from the offset of the error span on its
-- line, or 'maxBound' if they continue on later lines.
errorBundleShows ::
  forall s e.
  TraversableStream s =>
  -- | Format function for a single 'ParseError'
  (Maybe String -> SourcePos -> (Int -> Int) -> ParseError s e -> ShowS) ->
  -- | Parse error bundle to display
  ParseErrorBundle s e ->
  -- | Textual rendition of the bundle
  String
errorBundleShows format ParseErrorBundle{..} =
  let (r, _) = foldl f (id, bundlePosState) bundleErrors
   in r ""
  where
    f ::
      (ShowS, PosState s) ->
      ParseError s e ->
      (ShowS, PosState s)
    f (o, !pst) e = (o . format msline epos columns e, pst')
      where
        (msline, pst') = reachOffset (errorOffset e) pst
        epos = pstateSourcePos pst'
        columns n =
          let end = fst (reachOffsetEnd (errorOffset e + n) pst')
              column = unPos . sourceColumn
           in if sourceLine end == sourceLine epos
                then column end - column epos
                else maxBound

-- | Like 'parseErrorTextPretty', but returns 'ShowS'.
parseErrorTextShows ::
  forall s e.
  (VisualStream s, ShowErrorComponent e) =>
  ParseError s e ->
  ShowS
parseErrorTextShows (TrivialError _ us ps) =
  if isNothing us && E.null ps
    then showString "unknown parse error\n"
    else
      messageItemsPretty
        "unexpected "
        (showErrorItem @s `E.map` maybe E.empty E.singleton us)
        . messageItemsPretty "expecting " (showExpectedItems @s ps)
parseErrorTextShows (FancyError _ xs) =
  if E.null xs
    then showString "unknown fancy parse error\n"
    else
      foldr
        (\x k -> showString (showErrorFancy x) . showChar '\n' . k)
        id
        (E.toAscList xs)

-- | Pretty-print an 'ErrorItem'.
--
-- __Note__: before version /10.0.0/ this function took a @Proxy s@
-- argument.
--
-- @since 9.4.0
showErrorItem :: forall s p. VisualStream s => ErrorItem p (Token s) -> String
showErrorItem = \case
  Tokens ts -> showTokens @s ts
  Label label -> NE.toList label
  EndOfInput -> "end of input"
  Indentation (IndentationGreaterThan c) ->
    "indentation greater than " ++ show (unPos c)
  Indentation (IndentationEqualTo c) ->
    "indentation equal to " ++ show (unPos c)

-- | Pretty-print expected items, merging 'Indentation' items into one.
showExpectedItems ::
  forall s.
  VisualStream s =>
  Set (ErrorItem 'Expected (Token s)) ->
  Set String
showExpectedItems ps =
  case E.lookupMax ps of
    Just (Indentation _) ->
      E.insert (showIndentations is) (showErrorItem @s `E.map` xs)
    _ -> showErrorItem @s `E.map` ps
  where
    -- 'Indentation' items are the greatest.
    (xs, ys) = E.spanAntitone (\case Indentation _ -> False; _ -> True) ps
    is = [i | Indentation i <- E.toAscList ys]

-- | Pretty-print indentations as one item, omitting those that others
-- imply.
showIndentations :: [ErrorIndentation] -> String
showIndentations is =
  "indentation " ++ case show <$> lower of
    [] -> concat upper
    e : es -> "equal to " ++ orList e (es ++ upper) ""
  where
    eqs = [unPos c | IndentationEqualTo c <- is]
    (lower, upper) =
      case [unPos c | IndentationGreaterThan c <- is] of
        [] -> (eqs, [])
        gts ->
          let g = minimum gts
              bound = if g `elem` eqs then "at least " else "greater than "
           in (filter (< g) eqs, [bound ++ show g])

-- | Pretty-print an 'ErrorFancy'.
showErrorFancy :: ShowErrorComponent e => ErrorFancy e -> String
showErrorFancy = \case
  ErrorFail msg -> msg
  ErrorCustom a -> showErrorComponent a

-- | Get the number of tokens to highlight under a given 'ErrorFancy'.
errorFancyLength :: ShowErrorComponent e => ErrorFancy e -> Int
errorFancyLength = \case
  ErrorCustom a -> errorComponentLen a
  _ -> 1

-- | Transform a list of error messages into their textual representation.
messageItemsPretty ::
  -- | Prefix to prepend
  String ->
  -- | Collection of messages
  Set String ->
  -- | Result of rendering
  ShowS
messageItemsPretty prefix ts =
  case E.toAscList ts of
    [] -> id
    x : xs -> showString prefix . orList x xs . showChar '\n'

-- | Print a pretty list where items are separated with commas and the word
-- “or” according to the rules of English punctuation.
orList :: String -> [String] -> ShowS
orList x [] = showString x
orList x [y] = showString x . showString " or " . showString y
orList x xs = showString x . go xs
  where
    go [] = id
    go [y] = showString ", or " . showString y
    go (y : ys) = showString ", " . showString y . go ys
{-# INLINE orList #-}
