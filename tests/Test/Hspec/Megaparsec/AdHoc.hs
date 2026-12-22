{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- |
-- Module      :  Test.Hspec.Megaparsec.AdHoc
-- Copyright   :  © 2019–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Ad-hoc helpers used in Megaparsec's test suite.
module Test.Hspec.Megaparsec.AdHoc
  ( -- * Types
    Parser,
    AB (..),

    -- * Helpers to run parsers
    prs,
    prs',
    prs_,
    grs,
    grs',

    -- * Expectations
    shouldParse,
    shouldFailWith,
    succeedsLeaving,
    failsLeaving,

    -- * Other
    captureHandle,
    abcRow,
    rightOrder,
    scaleDown,
    getTabWidth,
    setTabWidth,
    strSourcePos,

    -- * Char and byte conversion
    toChar,
    fromChar,
  )
where

import Control.Exception (bracket)
import Control.Monad (unless)
import Control.Monad.RWS.Lazy qualified as L
import Control.Monad.RWS.Strict qualified as S
import Control.Monad.Reader
import Control.Monad.State.Lazy qualified as L
import Control.Monad.State.Strict qualified as S
import Control.Monad.Trans.Identity
import Control.Monad.Trans.RWS.CPS qualified as C
import Control.Monad.Trans.Writer.CPS qualified as C
import Control.Monad.Writer.Lazy qualified as L
import Control.Monad.Writer.Strict qualified as S
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.Char (chr, ord)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Set qualified as E
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Void
import Data.Word (Word8)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.IO (Handle, hClose, hFlush, readFile')
import System.IO.Temp (withSystemTempFile)
import Test.Hspec
import Test.QuickCheck

import Text.Megaparsec
import Text.Megaparsec.Debug (MonadParsecDbg)
import Text.Megaparsec.State (Layout (..), initialPosState, initialState)

----------------------------------------------------------------------------
-- Types

-- | The type of parser that consumes a 'String'.
type Parser = Parsec Void String

-- | A wrapper whose 'Arbitrary' instances draw characters from @\"abAB\"@,
-- so that generated strings often share prefixes and characters.
newtype AB a = AB a
  deriving (Show)

instance Arbitrary (AB Char) where
  arbitrary = AB <$> elements "abAB"

instance Arbitrary (AB String) where
  arbitrary = AB <$> listOf (elements "abAB")
  shrink (AB s) = AB <$> shrinkList (const []) s

instance Arbitrary (AB B.ByteString) where
  arbitrary =
    AB . B.pack . fmap (fromIntegral . ord) <$> listOf (elements "abAB")
  shrink (AB s) = AB . B.pack <$> shrinkList (const []) (B.unpack s)

----------------------------------------------------------------------------
-- Helpers to run parsers

-- | Apply the parser to the given input. This is a specialized version of
-- 'parse' that assumes empty file name.
prs ::
  -- | Parser to run
  Parser a ->
  -- | Input for the parser
  String ->
  -- | Result of parsing
  Either (ParseErrorBundle String Void) a
prs p = parse p ""

-- | Just like 'prs', but allows us to inspect the final state of the
-- parser.
prs' ::
  -- | Parser to run
  Parser a ->
  -- | Input for the parser
  String ->
  -- | Result of parsing
  (State String Void, Either (ParseErrorBundle String Void) a)
prs' p s = runParser' p (initialState "" s)

-- | Just like 'prs', but forces the parser to consume all input by adding
-- 'eof':
--
-- > prs_ p = parse (p <* eof) ""
prs_ ::
  -- | Parser to run
  Parser a ->
  -- | Input for the parser
  String ->
  -- | Result of parsing
  Either (ParseErrorBundle String Void) a
prs_ p = parse (p <* eof) ""

-- | Just like 'prs', but interprets given parser as various monads (tries
-- all supported monads transformers in turn).
grs ::
  -- | Parser to run
  (forall m. MonadParsecDbg Void String m => m a) ->
  -- | Input for the parser
  String ->
  -- | How to check result of parsing
  (Either (ParseErrorBundle String Void) a -> Expectation) ->
  Expectation
grs p s r = do
  r (prs p s)
  r (prs (runIdentityT p) s)
  r (prs (runReaderT p ()) s)
  r (prs (L.evalStateT p ()) s)
  r (prs (S.evalStateT p ()) s)
  r (prs (evalWriterTL p) s)
  r (prs (evalWriterTS p) s)
  r (prs (evalWriterTC p) s)
  r (prs (evalRWSTL p) s)
  r (prs (evalRWSTS p) s)
  r (prs (evalRWSTC p) s)

-- | 'grs'' to 'grs' is as 'prs'' to 'prs'.
grs' ::
  -- | Parser to run
  (forall m. MonadParsecDbg Void String m => m a) ->
  -- | Input for the parser
  String ->
  -- | How to check result of parsing
  ((State String Void, Either (ParseErrorBundle String Void) a) -> Expectation) ->
  Expectation
grs' p s r = do
  r (prs' p s)
  r (prs' (runIdentityT p) s)
  r (prs' (runReaderT p ()) s)
  r (prs' (L.evalStateT p ()) s)
  r (prs' (S.evalStateT p ()) s)
  r (prs' (evalWriterTL p) s)
  r (prs' (evalWriterTS p) s)
  r (prs' (evalWriterTC p) s)
  r (prs' (evalRWSTL p) s)
  r (prs' (evalRWSTS p) s)
  r (prs' (evalRWSTC p) s)

evalWriterTL :: Monad m => L.WriterT [Int] m a -> m a
evalWriterTL = fmap fst . L.runWriterT

evalWriterTS :: Monad m => S.WriterT [Int] m a -> m a
evalWriterTS = fmap fst . S.runWriterT

evalWriterTC :: Monad m => C.WriterT [Int] m a -> m a
evalWriterTC = fmap fst . C.runWriterT

evalRWSTL :: Monad m => L.RWST () [Int] () m a -> m a
evalRWSTL m = do
  (a, _, _) <- L.runRWST m () ()
  return a

evalRWSTS :: Monad m => S.RWST () [Int] () m a -> m a
evalRWSTS m = do
  (a, _, _) <- S.runRWST m () ()
  return a

evalRWSTC :: Monad m => C.RWST () [Int] () m a -> m a
evalRWSTC m = do
  (a, _, _) <- C.runRWST m () ()
  return a

----------------------------------------------------------------------------
-- Expectations

-- | Expect that parsing succeeds with the given result.
shouldParse ::
  ( HasCallStack,
    ShowErrorComponent e,
    VisualStream s,
    TraversableStream s,
    Show a,
    Eq a
  ) =>
  -- | Result of parsing
  Either (ParseErrorBundle s e) a ->
  -- | Expected result
  a ->
  Expectation
r `shouldParse` x = case r of
  Left b ->
    expectationFailure $
      "expected: "
        ++ show x
        ++ "\nbut parsing failed with:\n"
        ++ errorBundlePretty b
  Right x' -> x' `shouldBe` x

-- | Expect that parsing fails with the given parse error.
shouldFailWith ::
  ( HasCallStack,
    ShowErrorComponent e,
    VisualStream s,
    TraversableStream s,
    Show a
  ) =>
  -- | Result of parsing
  Either (ParseErrorBundle s e) a ->
  -- | Expected parse error
  ParseError s e ->
  Expectation
r `shouldFailWith` e = case r of
  Left b ->
    unless (bundleErrors b == e :| []) . expectationFailure $
      "expected:\n"
        ++ errorBundlePretty b{bundleErrors = e :| []}
        ++ "but parsing failed with:\n"
        ++ errorBundlePretty b
  Right x ->
    expectationFailure $
      "expected a failure, but parsing succeeded with: " ++ show x

-- | Expect that parsing succeeds leaving the given input unconsumed.
succeedsLeaving ::
  ( HasCallStack,
    ShowErrorComponent e,
    VisualStream s,
    TraversableStream s,
    Eq s,
    Show s
  ) =>
  -- | Final state and result of parsing
  (State s e, Either (ParseErrorBundle s e) a) ->
  -- | Expected unconsumed input
  s ->
  Expectation
(st, r) `succeedsLeaving` s = do
  case r of
    Left b ->
      expectationFailure $
        "expected a success, but parsing failed with:\n"
          ++ errorBundlePretty b
    Right _ -> return ()
  stateInput st `shouldBe` s

-- | Expect that parsing fails leaving the given input unconsumed.
failsLeaving ::
  (HasCallStack, Show a, Eq s, Show s) =>
  -- | Final state and result of parsing
  (State s e, Either (ParseErrorBundle s e) a) ->
  -- | Expected unconsumed input
  s ->
  Expectation
(st, r) `failsLeaving` s = do
  case r of
    Left _ -> return ()
    Right x ->
      expectationFailure $
        "expected a failure, but parsing succeeded with: " ++ show x
  stateInput st `shouldBe` s

----------------------------------------------------------------------------
-- Other

-- | Run the action and return what it prints to the given handle.
captureHandle :: Handle -> IO () -> IO String
captureHandle h action = do
  hFlush h
  withSystemTempFile "megaparsec-tests" $ \tempPath tempHandle -> do
    bracket (hDuplicate h) restore $ \_ -> do
      hDuplicateTo tempHandle h
      action
      hFlush h
    hClose tempHandle
    readFile' tempPath
  where
    restore h' = hDuplicateTo h' h >> hClose h'

-- | @abcRow a b c@ generates string consisting of character “a” repeated
-- @a@ times, character “b” repeated @b@ times, and character “c” repeated
-- @c@ times.
abcRow :: Int -> Int -> Int -> String
abcRow a b c = replicate a 'a' ++ replicate b 'b' ++ replicate c 'c'

-- | Check that the given parser returns the list in the right order.
rightOrder ::
  -- | The parser to test
  Parser String ->
  -- | Input for the parser
  String ->
  -- | Expected result
  String ->
  Spec
rightOrder p s s' =
  it "produces the list in the right order" $
    prs_ p s `shouldParse` s'

-- | Get tab width from 'PosState'. Use with care only for testing.
getTabWidth :: MonadParsec e s m => m Pos
getTabWidth = pstateTabWidth . statePosState <$> getParserState

-- | Set tab width in 'PosState'. Use with care only for testing.
setTabWidth :: MonadParsec e s m => Pos -> m ()
setTabWidth w = updateParserState $ \st ->
  let pst = statePosState st
   in st{statePosState = pst{pstateTabWidth = w}}

-- | Scale down.
scaleDown :: Gen a -> Gen a
scaleDown = scale (`div` 4)

-- | A helper function that is used to advance 'SourcePos' given a 'String'.
strSourcePos :: Pos -> SourcePos -> String -> SourcePos
strSourcePos tabWidth ipos input =
  let (_, pst') = reachOffset maxBound pstate in pstateSourcePos pst'
  where
    pstate =
      (initialPosState "" input)
        { pstateSourcePos = ipos,
          pstateTabWidth = tabWidth
        }

----------------------------------------------------------------------------
-- Char and byte conversion

-- | Convert a byte to char.
toChar :: Word8 -> Char
toChar = chr . fromIntegral

-- | Convert a char to byte.
fromChar :: Char -> Maybe Word8
fromChar x =
  let p = ord x
   in if p > 0xff
        then Nothing
        else Just (fromIntegral p)

----------------------------------------------------------------------------
-- Arbitrary instances

instance Arbitrary Void where
  arbitrary = error "Arbitrary Void"

instance Arbitrary Pos where
  arbitrary = mkPos <$> (getSmall . getPositive <$> arbitrary)

instance Arbitrary SourcePos where
  arbitrary =
    SourcePos
      <$> scaleDown arbitrary
      <*> arbitrary
      <*> arbitrary

instance Arbitrary t => Arbitrary (ErrorItem 'Expected t) where
  arbitrary = oneof [arbitraryItem, Indentation <$> arbitrary]

instance Arbitrary t => Arbitrary (ErrorItem 'Unexpected t) where
  arbitrary = arbitraryItem

instance Arbitrary ErrorIndentation where
  arbitrary =
    oneof
      [ IndentationGreaterThan <$> arbitrary,
        IndentationEqualTo <$> arbitrary
      ]

-- | Generate an 'ErrorItem' of either polarity.
arbitraryItem :: Arbitrary t => Gen (ErrorItem p t)
arbitraryItem =
  oneof
    [ Tokens <$> (NE.fromList . getNonEmpty <$> arbitrary),
      Label <$> (NE.fromList . getNonEmpty <$> arbitrary),
      return EndOfInput
    ]

instance Arbitrary (ErrorFancy a) where
  arbitrary = ErrorFail <$> scaleDown arbitrary

instance
  (Arbitrary (Token s), Ord (Token s), Ord e) =>
  Arbitrary (ParseError s e)
  where
  arbitrary =
    oneof
      [ TrivialError
          <$> offset
          <*> arbitrary
          <*> (E.fromList <$> scaleDown arbitrary),
        FancyError
          <$> offset
          <*> (E.fromList <$> scaleDown arbitrary)
      ]
    where
      -- Errors at the same offset are merged, which is the interesting
      -- case, so collisions should be common.
      offset = choose (0, 3)

instance Arbitrary s => Arbitrary (State s e) where
  arbitrary = do
    input <- scaleDown arbitrary
    offset <- choose (1, 10000)
    pstate :: PosState s <- arbitrary
    return
      State
        { stateInput = input,
          stateOffset = offset,
          statePosState =
            pstate
              { pstateInput = input,
                pstateOffset = offset
              },
          stateParseErrors = [],
          stateHints = E.empty
        }

instance Arbitrary s => Arbitrary (PosState s) where
  arbitrary =
    PosState
      <$> arbitrary
      <*> choose (1, 10000)
      <*> arbitrary
      <*> (mkPos <$> choose (1, 20))
      <*> scaleDown arbitrary
      <*> (Layout <$> arbitrary <*> arbitrary <*> arbitrary)

instance Arbitrary T.Text where
  arbitrary = T.pack <$> arbitrary

instance Arbitrary TL.Text where
  arbitrary = TL.fromChunks <$> scaleDown arbitrary

instance Arbitrary B.ByteString where
  arbitrary = B.pack <$> arbitrary

instance Arbitrary BL.ByteString where
  arbitrary = BL.fromChunks <$> scaleDown arbitrary
