{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Text.Megaparsec.StreamSpec (spec) where

import Control.Monad
import Data.Bifunctor (bimap)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, isControl, isSpace)
import Data.Coerce (Coercible, coerce)
import Data.Foldable (toList)
import qualified Data.List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Proxy
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.String (IsString, fromString)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Void
import Data.Word (Word8)
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.AdHoc
import Text.Megaparsec
import Text.Megaparsec.Error.Builder
import Text.Megaparsec.State (initialPosState)
import qualified Text.Megaparsec.Unicode as Unicode

spec :: Spec
spec = do
  describe "String instance of Stream" $ do
    describeStream sproxy id id
    describeShowTokens sproxy quotedCharGen
    describeReachOffset charAlphabet id id

  describe "ByteString instance of Stream" $ do
    describeStream bproxy B.pack B.unpack
    describeShowTokens bproxy quotedWordGen
    describeReachOffset
      byteAlphabet
      (B.pack . fmap fromChar')
      (fmap toChar . B.unpack)
    describe "column calculation" $
      it "advances columns by the display width of the byte as Latin-1" $
        forM_ (filter (`notElem` [0x09, 0x0a]) [minBound .. maxBound]) $ \w -> do
          let pst =
                PosState
                  { pstateInput = B.singleton w,
                    pstateOffset = 0,
                    pstateSourcePos = initialPos "",
                    pstateTabWidth = defaultTabWidth,
                    pstateLinePrefix = ""
                  }
              c = sourceColumn (pstateSourcePos (reachOffsetNoLine 1 pst))
          (w, unPos c)
            `shouldBe` (w, 1 + Unicode.charLength (chr (fromIntegral w)))

  describe "Lazy ByteString instance of Stream" $ do
    describeStream blproxy (BL.fromChunks . fmap B.pack . chunked) BL.unpack
    describeShowTokens blproxy quotedWordGen
    describeReachOffset
      byteAlphabet
      (BL.fromChunks . fmap (B.pack . fmap fromChar') . chunked)
      (fmap toChar . BL.unpack)

  describe "Text instance of Stream" $ do
    describeStream tproxy T.pack T.unpack
    describeShowTokens tproxy quotedCharGen
    describeReachOffset charAlphabet T.pack T.unpack

  describe "Lazy Text instance of Stream" $ do
    describeStream tlproxy (TL.fromChunks . fmap T.pack . chunked) TL.unpack
    describeShowTokens tlproxy quotedCharGen
    describeReachOffset
      charAlphabet
      (TL.fromChunks . fmap T.pack . chunked)
      TL.unpack

  describe "Seq instance of Stream" $ do
    describeStream (Proxy @(Seq Char)) Seq.fromList toList
    describeShowTokens (Proxy @(Seq Char)) quotedCharGen
    describeReachOffset charAlphabet Seq.fromList toList

  describe "ShareInput instances of Stream" $ do
    describe "ByteString" $ do
      describeWrapper
        (Proxy @B.ByteString)
        (Proxy @(ShareInput B.ByteString))
      describeStream
        (Proxy @(ShareInput B.ByteString))
        (ShareInput . B.pack)
        (B.unpack . unShareInput)
    describe "Lazy ByteString" $ do
      describeWrapper
        (Proxy @BL.ByteString)
        (Proxy @(ShareInput BL.ByteString))
      describeStream
        (Proxy @(ShareInput BL.ByteString))
        (ShareInput . BL.fromChunks . fmap B.pack . chunked)
        (BL.unpack . unShareInput)
    describe "Text" $ do
      describeWrapper
        (Proxy @T.Text)
        (Proxy @(ShareInput T.Text))
      describeStream
        (Proxy @(ShareInput T.Text))
        (ShareInput . T.pack)
        (T.unpack . unShareInput)
    describe "Lazy Text" $ do
      describeWrapper
        (Proxy @TL.Text)
        (Proxy @(ShareInput TL.Text))
      describeStream
        (Proxy @(ShareInput TL.Text))
        (ShareInput . TL.fromChunks . fmap T.pack . chunked)
        (TL.unpack . unShareInput)

  describe "NoShareInput instances of Stream" $ do
    describe "ByteString" $ do
      describeWrapper
        (Proxy @B.ByteString)
        (Proxy @(NoShareInput B.ByteString))
      describeStream
        (Proxy @(NoShareInput B.ByteString))
        (NoShareInput . B.pack)
        (B.unpack . unNoShareInput)
    describe "Lazy ByteString" $ do
      describeWrapper
        (Proxy @BL.ByteString)
        (Proxy @(NoShareInput BL.ByteString))
      describeStream
        (Proxy @(NoShareInput BL.ByteString))
        (NoShareInput . BL.fromChunks . fmap B.pack . chunked)
        (BL.unpack . unNoShareInput)
    describe "Text" $ do
      describeWrapper
        (Proxy @T.Text)
        (Proxy @(NoShareInput T.Text))
      describeStream
        (Proxy @(NoShareInput T.Text))
        (NoShareInput . T.pack)
        (T.unpack . unNoShareInput)
    describe "Lazy Text" $ do
      describeWrapper
        (Proxy @TL.Text)
        (Proxy @(NoShareInput TL.Text))
      describeStream
        (Proxy @(NoShareInput TL.Text))
        (NoShareInput . TL.fromChunks . fmap T.pack . chunked)
        (TL.unpack . unNoShareInput)

  describe "default methods of Stream" $
    describeStream
      (Proxy @MinimalStream)
      MinimalStream
      (\(MinimalStream s) -> s)

  describe "default methods of TraversableStream" $ do
    describe "reachOffsetNoLine" $
      it "is the second component of reachOffset" $
        property $ \(pst :: PosState String) (NonNegative d) -> do
          let o = pstateOffset pst + d
          reachOffsetNoLine o (coerce pst :: PosState ReachOffsetOnly)
            `shouldBe` coerce (snd (reachOffset o pst))
    describe "reachOffset" $ do
      it "returns no line and the result of reachOffsetNoLine" $
        property $ \(pst :: PosState String) (NonNegative d) -> do
          let o = pstateOffset pst + d
          reachOffset o (coerce pst :: PosState ReachOffsetNoLineOnly)
            `shouldBe` (Nothing, coerce (reachOffsetNoLine o pst))
      it "makes errorBundlePretty omit the offending line" $ do
        let s = ReachOffsetNoLineOnly "abc"
            pe = err 1 (utok 'b' <> etok 'd')
        errorBundlePretty
          (ParseErrorBundle (pe :| []) (initialPosState "" s) :: PEB)
          `shouldBe` "1:2:\nunexpected 'b'\nexpecting 'd'\n"

----------------------------------------------------------------------------
-- Helpers

-- | Generic block of tests for the methods of 'Stream', which are checked
-- against the corresponding operations on lists of tokens.
describeStream ::
  forall s.
  ( Stream s,
    Arbitrary (Token s),
    CoArbitrary (Token s),
    Function (Token s),
    Show (Token s),
    Arbitrary (Tokens s),
    Show (Tokens s)
  ) =>
  -- | 'Proxy' that clarifies the type of stream
  Proxy s ->
  -- | How to construct a stream from a list of tokens
  ([Token s] -> s) ->
  -- | How to convert a stream back to a list of tokens
  (s -> [Token s]) ->
  Spec
describeStream pxy fromTokens toTokens = do
  describe "tokenToChunk" $
    it "produces the same result as singleton with tokensToChunk" $
      property $ \t ->
        tokenToChunk pxy t === tokensToChunk pxy [t]
  describe "tokensToChunk" $
    it "list of tokens is isomorphic to chunk" $
      property $ \ts ->
        chunkToTokens pxy (tokensToChunk pxy ts) === ts
  describe "chunkToTokens" $
    it "chunk is isomorphic to list of tokens" $
      property $ \chk ->
        tokensToChunk pxy (chunkToTokens pxy chk) === chk
  describe "chunkLength" $
    it "returns correct length of given chunk" $
      property $ \chk ->
        chunkLength pxy chk === length (chunkToTokens pxy chk)
  describe "chunkEmpty" $
    it "only true when chunkLength returns 0" $
      property $ \chk ->
        chunkEmpty pxy chk === (chunkLength pxy chk <= 0)
  describe "take1_" $
    it "unconses a token" $
      property $ \ts ->
        fmap (fmap toTokens) (take1_ (fromTokens ts)) === Data.List.uncons ts
  describe "takeN_" $
    it "returns a chunk of the requested length and the rest" $
      property $ \n ts ->
        fmap (bimap (chunkToTokens pxy) toTokens) (takeN_ n (fromTokens ts))
          === takeN n ts
  describe "takeWhile_" $
    it "extracts a chunk that is a prefix consisting of matching tokens" $
      property $ \(Fn f) ts ->
        bimap (chunkToTokens pxy) toTokens (takeWhile_ f (fromTokens ts))
          === span f ts
  where
    takeN n ts
      | n <= 0 = Just ([], ts)
      | null ts = Nothing
      | otherwise = Just (splitAt n ts)

-- | Generic block of tests for the 'showTokens' method.
describeShowTokens ::
  forall s.
  ( VisualStream s,
    IsString (Tokens s),
    Show (Token s),
    Arbitrary (Token s)
  ) =>
  -- | 'Proxy' that clarifies the type of stream
  Proxy s ->
  -- | Generator of tokens that should be simply quoted
  Gen (Token s) ->
  Spec
describeShowTokens pxy quotedTokGen =
  describe "showTokens" $ do
    let f :: Tokens s -> String -> Expectation
        f x y = showTokens pxy (NE.fromList $ chunkToTokens pxy x) `shouldBe` y
    forM_ namedTokens $ \(x, name) ->
      it ("shows " ++ name ++ " correctly") (f (fromString x) name)
    it "shows other single characters in single quotes" $
      property $
        forAll quotedTokGen $ \x -> do
          let r = showTokens pxy (x :| [])
          head r `shouldBe` '\''
          last r `shouldBe` '\''
    it "shows strings in double quotes" $
      property $ \x (NonEmpty xs) -> do
        let r = showTokens pxy (x :| xs)
        when (r == "crlf newline") discard
        head r `shouldBe` '\"'
        last r `shouldBe` '\"'
    it "shows control characters in longer strings in angle brackets" $
      f "{\n" "\"{<newline>\""

-- | Tokens that 'showTokens' renders by name.
namedTokens :: [(String, String)]
namedTokens =
  [ ("\r\n", "crlf newline"),
    ("\NUL", "null"),
    ("\SOH", "start of heading"),
    ("\STX", "start of text"),
    ("\ETX", "end of text"),
    ("\EOT", "end of transmission"),
    ("\ENQ", "enquiry"),
    ("\ACK", "acknowledge"),
    ("\BEL", "bell"),
    ("\BS", "backspace"),
    ("\t", "tab"),
    ("\n", "newline"),
    ("\v", "vertical tab"),
    ("\f", "form feed"),
    ("\r", "carriage return"),
    ("\SO", "shift out"),
    ("\SI", "shift in"),
    ("\DLE", "data link escape"),
    ("\DC1", "device control one"),
    ("\DC2", "device control two"),
    ("\DC3", "device control three"),
    ("\DC4", "device control four"),
    ("\NAK", "negative acknowledge"),
    ("\SYN", "synchronous idle"),
    ("\ETB", "end of transmission block"),
    ("\CAN", "cancel"),
    ("\EM", "end of medium"),
    ("\SUB", "substitute"),
    ("\ESC", "escape"),
    ("\FS", "file separator"),
    ("\GS", "group separator"),
    ("\RS", "record separator"),
    ("\US", "unit separator"),
    ("\DEL", "delete"),
    (" ", "space"),
    ("\160", "non-breaking space")
  ]

-- | Check 'reachOffset' and 'reachOffsetNoLine' against 'reachOffsetModel'
-- when they are called with increasing offsets on a 'PosState' whose offset
-- matches its input.
describeReachOffset ::
  TraversableStream s =>
  -- | Characters to build inputs from
  String ->
  -- | How to construct a stream from a 'String'
  (String -> s) ->
  -- | How to convert a stream back to a 'String'
  (s -> String) ->
  Spec
describeReachOffset alphabet fromStr toStr = do
  describe "reachOffset" $
    it "agrees with the reference model" $
      forAll gen $ \(pst, os) ->
        fmap
          (fmap (mapInput toStr))
          (steps reachOffset (mapInput fromStr pst) os)
          === steps reachOffsetModel pst os
  describe "reachOffsetNoLine" $
    it "agrees with the reference model except for the line prefix" $
      forAll gen $ \(pst, os) ->
        fmap (mapInput toStr) (steps' (mapInput fromStr pst) os)
          === fmap (keepPrefix pst . snd) (steps reachOffsetModel pst os)
  where
    gen = do
      pst <- arbitrary :: Gen (PosState String)
      s <- listOf (elements alphabet)
      let o = pstateOffset pst
      os <- Data.List.sort <$> listOf (choose (o, o + length s + 1))
      return (pst{pstateInput = s}, os)
    steps f pst = drop 1 . scanl (\(_, p) o -> f o p) (Nothing, pst)
    steps' pst = drop 1 . scanl (flip reachOffsetNoLine) pst
    keepPrefix pst p = p{pstateLinePrefix = pstateLinePrefix pst}

-- | A reference implementation of 'reachOffset' for 'String'.
reachOffsetModel ::
  -- | Offset to reach
  Int ->
  PosState String ->
  (Maybe String, PosState String)
reachOffsetModel o pst =
  ( Just (if null line then "<empty line>" else line),
    pst
      { pstateInput = post,
        pstateOffset = max o (pstateOffset pst),
        pstateSourcePos = spos,
        pstateLinePrefix = prefix
      }
  )
  where
    (pre, post) = splitAt (o - pstateOffset pst) (pstateInput pst)
    (spos, prefix) =
      foldl step (pstateSourcePos pst, pstateLinePrefix pst) pre
    step (SourcePos n l c, x) ch
      | ch == '\n' = (SourcePos n (l <> pos1) pos1, "")
      | ch == '\t' = (SourcePos n l (toNextTab w c), x ++ [ch])
      | otherwise = (SourcePos n l (advance c ch), x ++ [ch])
    line = expand 0 (prefix ++ takeWhile (/= '\n') post)
    expand _ [] = []
    expand i ('\t' : xs) =
      let k = unPos w - i `rem` unPos w
       in replicate k ' ' ++ expand (i + k) xs
    expand i (x : xs) = x : expand (i + Unicode.charLength x) xs
    advance c ch = mkPos (unPos c + Unicode.charLength ch)
    w = pstateTabWidth pst

-- | Characters that exercise every rule of 'reachOffset': newlines, tabs,
-- and characters that take zero, one, and two columns.
charAlphabet :: String
charAlphabet = "ab\n\t\173\769\28450"

-- | Like 'charAlphabet', but within the range of bytes.
byteAlphabet :: String
byteAlphabet = "ab\n\t\7\133\173\233"

-- | Apply a function to the input of a 'PosState'.
mapInput :: (s -> s') -> PosState s -> PosState s'
mapInput f pst = pst{pstateInput = f (pstateInput pst)}

-- | Convert a 'Char' below 256 to a byte.
fromChar' :: Char -> Word8
fromChar' = fromIntegral . fromEnum

-- | Check that a wrapper shows tokens and reaches offsets in the same way
-- as the stream that it wraps.
describeWrapper ::
  forall s w.
  ( VisualStream s,
    TraversableStream s,
    VisualStream w,
    TraversableStream w,
    Token w ~ Token s,
    Coercible s w,
    Eq s,
    Show s,
    Arbitrary s,
    Show (Token s),
    Arbitrary (Token s)
  ) =>
  -- | 'Proxy' that clarifies the type of the wrapped stream
  Proxy s ->
  -- | 'Proxy' that clarifies the type of the wrapper
  Proxy w ->
  Spec
describeWrapper ps pw = do
  it "shows tokens as the wrapped stream does" $
    property $ \ts -> do
      showTokens pw ts `shouldBe` showTokens ps ts
      tokensLength pw ts `shouldBe` tokensLength ps ts
  it "reaches offsets as the wrapped stream does" $
    property $ \(pst :: PosState s) (NonNegative d) -> do
      let o = pstateOffset pst + d
          pst' = coerce pst :: PosState w
      coerce (reachOffset o pst') `shouldBe` reachOffset o pst
      coerce (reachOffsetNoLine o pst') `shouldBe` reachOffsetNoLine o pst

-- | Split a list into chunks of 1, 2, and 3 elements in turn, so that a
-- lazy stream made of them has chunk boundaries everywhere.
chunked :: [a] -> [[a]]
chunked = go 1
  where
    go _ [] = []
    go n xs = take n xs : go (n `mod` 3 + 1) (drop n xs)

-- | A 'String' whose 'Stream' instance defines only the methods that have
-- no default implementation.
newtype MinimalStream = MinimalStream String

instance Stream MinimalStream where
  type Token MinimalStream = Char
  type Tokens MinimalStream = String
  tokensToChunk Proxy = id
  chunkToTokens Proxy = id
  chunkLength Proxy = length
  take1_ (MinimalStream s) = coerce (take1_ s)
  takeN_ n (MinimalStream s) = coerce (takeN_ n s)
  takeWhile_ f (MinimalStream s) = coerce (takeWhile_ f s)

-- | A 'String' whose 'TraversableStream' instance defines only
-- 'reachOffset'.
newtype ReachOffsetOnly = ReachOffsetOnly String
  deriving newtype (Eq, Show, Stream)

instance TraversableStream ReachOffsetOnly where
  reachOffset o pst = coerce (reachOffset o (coerce pst :: PosState String))

-- | A 'String' whose 'TraversableStream' instance defines only
-- 'reachOffsetNoLine'.
newtype ReachOffsetNoLineOnly = ReachOffsetNoLineOnly String
  deriving newtype (Eq, Show, Stream, VisualStream)

instance TraversableStream ReachOffsetNoLineOnly where
  reachOffsetNoLine o pst =
    coerce (reachOffsetNoLine o (coerce pst :: PosState String))

-- | A parse error bundle for 'ReachOffsetNoLineOnly'.
type PEB = ParseErrorBundle ReachOffsetNoLineOnly Void

-- | Get the next tab position given the tab width and the current column.
toNextTab ::
  -- | Tab width
  Pos ->
  -- | Current column
  Pos ->
  -- | Column of next tab position
  Pos
toNextTab w' c' = mkPos $ c + w - ((c - 1) `rem` w)
  where
    w = unPos w'
    c = unPos c'

quotedCharGen :: Gen Char
quotedCharGen = arbitrary `suchThat` isQuotedChar

quotedWordGen :: Gen Word8
quotedWordGen = arbitrary `suchThat` (isQuotedChar . toChar)

-- | Return 'True' if the 'Char' should be simply quoted by the 'showTokens'
-- method, i.e. it's not a character with a special representation.
isQuotedChar :: Char -> Bool
isQuotedChar x = not (isControl x) && not (isSpace x)
