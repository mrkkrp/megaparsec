{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
-- Module      :  Text.Megaparsec.Stream
-- Copyright   :  © 2015–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Megaparsec's input stream facilities.
--
-- You probably do not want to import this module directly because
-- "Text.Megaparsec" re-exports it anyway.
--
-- @since 6.0.0
module Text.Megaparsec.Stream
  ( Stream (..),
    VisualStream (..),
    TraversableStream (..),
  )
where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Char (chr)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List qualified
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import Data.Sequence qualified as S
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Word (Word8)

import Text.Megaparsec.Pos
import Text.Megaparsec.Unicode qualified as Unicode

-- | Type class for inputs that can be consumed by the library.
--
-- The chunks that the instances for 'T.Text' and 'B.ByteString' return are
-- slices of the input, so holding on to one keeps the whole input alive, or
-- with lazy input the chunks of the input that the slice spans. Copy the
-- chunks that you keep, for example with 'T.copy' or 'B.copy', if that
-- matters.
--
-- Methods whose type does not mention @s@ outside 'Token' and 'Tokens',
-- such as 'chunkLength', take the stream type as a type application:
-- @chunkLength \@s chunk@.
--
-- __Note__: before version /9.0.0/ the class included the methods from
-- 'VisualStream' and 'TraversableStream'.
--
-- __Note__: before version /10.0.0/ such methods took a @Proxy s@ argument
-- instead.
class (Ord (Token s), Ord (Tokens s)) => Stream s where
  -- | Type of token in the stream.
  type Token s :: Type

  -- | Type of “chunk” of the stream.
  type Tokens s :: Type

  -- | Lift a single token to a chunk of the stream. The default
  -- implementation is:
  --
  -- > tokenToChunk = tokensToChunk @s . pure
  --
  -- However, for some types of stream there may be a more efficient way to
  -- lift.
  tokenToChunk :: Token s -> Tokens s
  tokenToChunk = tokensToChunk @s . pure

  -- | The first method that establishes the isomorphism between a list of
  -- tokens and a chunk of the stream. A valid implementation should satisfy:
  --
  -- > chunkToTokens @s (tokensToChunk @s ts) == ts
  --
  -- The default implementation, for chunks that are lists of tokens, is
  -- 'id'.
  tokensToChunk :: [Token s] -> Tokens s
  default tokensToChunk :: Tokens s ~ [Token s] => [Token s] -> Tokens s
  tokensToChunk = id

  -- | The second method that establishes the isomorphism between a list of
  -- tokens and a chunk of the stream. A valid implementation should satisfy:
  --
  -- > tokensToChunk @s (chunkToTokens @s chunk) == chunk
  --
  -- The default implementation, for chunks that are lists of tokens, is
  -- 'id'.
  chunkToTokens :: Tokens s -> [Token s]
  default chunkToTokens :: Tokens s ~ [Token s] => Tokens s -> [Token s]
  chunkToTokens = id

  -- | Return the length of a chunk of the stream. The default
  -- implementation is:
  --
  -- > chunkLength = length . chunkToTokens @s
  chunkLength :: Tokens s -> Int
  chunkLength = length . chunkToTokens @s

  -- | Check if a chunk of the stream is empty. The default implementation
  -- is in terms of the more general 'chunkLength':
  --
  -- > chunkEmpty ts = chunkLength @s ts <= 0
  --
  -- However, for many streams there may be a more efficient implementation.
  chunkEmpty :: Tokens s -> Bool
  chunkEmpty ts = chunkLength @s ts <= 0

  -- | Extract a single token from the stream. Return 'Nothing' if the
  -- stream is empty.
  take1_ :: s -> Maybe (Token s, s)

  -- | @'takeN_' n s@ should try to extract a chunk of length @n@, or if the
  -- stream is too short, the rest of the stream. A valid implementation
  -- should follow the rules:
  --
  --     * If the requested length @n@ is 0 (or less), 'Nothing' should
  --       never be returned, instead @'Just' (\"\", s)@ should be returned,
  --       where @\"\"@ stands for the empty chunk, and @s@ is the original
  --       stream (second argument).
  --     * If the requested length is greater than 0 and the stream is
  --       empty, 'Nothing' should be returned indicating end of input.
  --     * In other cases, take a chunk of length @n@ (or shorter if the
  --       stream is not long enough) from the input stream and return the
  --       chunk along with the rest of the stream.
  --
  -- The default implementation takes tokens one by one with 'take1_'.
  takeN_ :: Int -> s -> Maybe (Tokens s, s)
  takeN_ n s
    | n <= 0 = Just (tokensToChunk @s [], s)
    | otherwise = do
        (t, s') <- take1_ s
        let (ts, s'') = go (n - 1) s'
        Just (tokensToChunk @s (t : ts), s'')
    where
      go k r
        | k <= 0 = ([], r)
        | otherwise = case take1_ r of
            Nothing -> ([], r)
            Just (t, r') -> let (ts, r'') = go (k - 1) r' in (t : ts, r'')

  -- | Extract a chunk of the stream, taking tokens while the supplied
  -- predicate returns 'True'. Return the chunk and the rest of the stream.
  --
  -- For many types of streams, this method allows for significant
  -- performance improvements, although it is not strictly necessary from a
  -- conceptual point of view. The default implementation takes tokens one
  -- by one with 'take1_'.
  takeWhile_ :: (Token s -> Bool) -> s -> (Tokens s, s)
  takeWhile_ f s = let (ts, s') = go s in (tokensToChunk @s ts, s')
    where
      go r = case take1_ r of
        Just (t, r') | f t -> let (ts, r'') = go r' in (t : ts, r'')
        _ -> ([], r)

-- | @since 9.0.0
instance Ord a => Stream [a] where
  type Token [a] = a
  type Tokens [a] = [a]
  tokenToChunk = pure
  tokensToChunk = id
  chunkToTokens = id
  chunkLength = length
  chunkEmpty = null
  take1_ [] = Nothing
  take1_ (t : ts) = Just (t, ts)
  takeN_ n s
    | n <= 0 = Just ([], s)
    | null s = Nothing
    | otherwise = Just (splitAt n s)
  takeWhile_ = span

-- | @since 9.0.0
instance Ord a => Stream (S.Seq a) where
  type Token (S.Seq a) = a
  type Tokens (S.Seq a) = S.Seq a
  tokenToChunk = pure
  tokensToChunk = S.fromList
  chunkToTokens = toList
  chunkLength = length
  chunkEmpty = null
  take1_ S.Empty = Nothing
  take1_ (t S.:<| ts) = Just (t, ts)
  takeN_ n s
    | n <= 0 = Just (S.empty, s)
    | null s = Nothing
    | otherwise = Just (S.splitAt n s)
  takeWhile_ = S.spanl

instance Stream B.ByteString where
  type Token B.ByteString = Word8
  type Tokens B.ByteString = B.ByteString
  tokenToChunk = B.singleton
  tokensToChunk = B.pack
  chunkToTokens = B.unpack
  chunkLength = B.length
  chunkEmpty = B.null
  take1_ = B.uncons
  takeN_ n s
    | n <= 0 = Just (B.empty, s)
    | B.null s = Nothing
    | otherwise = Just (B.splitAt n s)
  takeWhile_ = B.span
  {-# INLINE tokenToChunk #-}
  {-# INLINE tokensToChunk #-}
  {-# INLINE chunkToTokens #-}
  {-# INLINE chunkLength #-}
  {-# INLINE chunkEmpty #-}
  {-# INLINE take1_ #-}
  {-# INLINE takeN_ #-}
  {-# INLINE takeWhile_ #-}

instance Stream BL.ByteString where
  type Token BL.ByteString = Word8
  type Tokens BL.ByteString = BL.ByteString
  tokenToChunk = BL.singleton
  tokensToChunk = BL.pack
  chunkToTokens = BL.unpack
  chunkLength = fromIntegral . BL.length
  chunkEmpty = BL.null
  take1_ = BL.uncons
  takeN_ n s
    | n <= 0 = Just (BL.empty, s)
    | BL.null s = Nothing
    | otherwise = Just (BL.splitAt (fromIntegral n) s)
  takeWhile_ = BL.span
  {-# INLINE tokenToChunk #-}
  {-# INLINE tokensToChunk #-}
  {-# INLINE chunkToTokens #-}
  {-# INLINE chunkLength #-}
  {-# INLINE chunkEmpty #-}
  {-# INLINE take1_ #-}
  {-# INLINE takeN_ #-}
  {-# INLINE takeWhile_ #-}

instance Stream T.Text where
  type Token T.Text = Char
  type Tokens T.Text = T.Text
  tokenToChunk = T.singleton
  tokensToChunk = T.pack
  chunkToTokens = T.unpack
  chunkLength = T.length
  chunkEmpty = T.null
  take1_ = T.uncons
  takeN_ n s
    | n <= 0 = Just (T.empty, s)
    | T.null s = Nothing
    | otherwise = Just (T.splitAt n s)
  takeWhile_ f = T.span (f $!)
  {-# INLINE tokenToChunk #-}
  {-# INLINE tokensToChunk #-}
  {-# INLINE chunkToTokens #-}
  {-# INLINE chunkLength #-}
  {-# INLINE chunkEmpty #-}
  {-# INLINE take1_ #-}
  {-# INLINE takeN_ #-}
  {-# INLINE takeWhile_ #-}

instance Stream TL.Text where
  type Token TL.Text = Char
  type Tokens TL.Text = TL.Text
  tokenToChunk = TL.singleton
  tokensToChunk = TL.pack
  chunkToTokens = TL.unpack
  chunkLength = fromIntegral . TL.length
  chunkEmpty = TL.null
  take1_ = TL.uncons
  takeN_ n s
    | n <= 0 = Just (TL.empty, s)
    | TL.null s = Nothing
    | otherwise = Just (TL.splitAt (fromIntegral n) s)
  takeWhile_ f = TL.span (f $!)
  {-# INLINE tokenToChunk #-}
  {-# INLINE tokensToChunk #-}
  {-# INLINE chunkToTokens #-}
  {-# INLINE chunkLength #-}
  {-# INLINE chunkEmpty #-}
  {-# INLINE take1_ #-}
  {-# INLINE takeN_ #-}
  {-# INLINE takeWhile_ #-}

-- | Type class for inputs that can also be used for debugging. Like those
-- of 'Stream', its methods take the stream type as a type application.
--
-- @since 9.0.0
class Stream s => VisualStream s where
  -- | Pretty-print a non-empty stream of tokens. This function is also used
  -- to print single tokens (represented as singleton lists).
  --
  -- @since 7.0.0
  showTokens :: NonEmpty (Token s) -> String

  -- | Return the number of characters that a non-empty stream of tokens
  -- spans. The default implementation is sufficient if every token spans
  -- exactly 1 character.
  --
  -- @since 8.0.0
  tokensLength :: NonEmpty (Token s) -> Int
  tokensLength = NE.length

instance VisualStream String where
  showTokens = stringPretty
  tokensLength = Unicode.stringLength

instance VisualStream B.ByteString where
  showTokens = stringPretty . fmap (chr . fromIntegral)

instance VisualStream BL.ByteString where
  showTokens = stringPretty . fmap (chr . fromIntegral)

instance VisualStream T.Text where
  showTokens = stringPretty
  tokensLength = Unicode.stringLength

instance VisualStream TL.Text where
  showTokens = stringPretty
  tokensLength = Unicode.stringLength

-- | @since 10.0.0
instance VisualStream (S.Seq Char) where
  showTokens = stringPretty
  tokensLength = Unicode.stringLength

-- | Type class for inputs that can also be used for error reporting.
--
-- @since 9.0.0
class Stream s => TraversableStream s where
  {-# MINIMAL reachOffset | reachOffsetNoLine #-}

  -- | Given an offset @o@ and an initial 'PosState', adjust the state in such
  -- a way that it starts at the offset.
  --
  -- Return two values (in order):
  --
  --     * 'Maybe' 'String' representing the line on which the given offset
  --       @o@ is located. It can be omitted (i.e. 'Nothing'); in that case
  --       error reporting functions will not show offending lines. If
  --       returned, the line should satisfy a number of conditions that are
  --       described below.
  --     * The updated 'PosState' which can be in turn used to locate
  --       another offset @o'@ given that @o' >= o@. It must keep the
  --       'pstateLayout' of the initial 'PosState'.
  --
  -- The 'String' representing the offending line in the input stream should
  -- satisfy the following:
  --
  --     * It should adequately represent the location of the token at the
  --       offset of interest, that is, the character at 'sourceColumn' of the
  --       returned 'SourcePos' should correspond to the token at the offset
  --       @o@.
  --     * It should not include the newline at the end.
  --     * It should not be empty; if the line happens to be empty, it
  --       should be replaced with the string @\"\<empty line\>\"@.
  --     * Tab characters should be replaced by an appropriate number of
  --       spaces, which is determined by the 'pstateTabWidth' field of
  --       'PosState'.
  --
  -- __Note__: the type signature of the function was changed in version
  -- /9.0.0/.
  --
  -- @since 7.0.0
  reachOffset ::
    -- | Offset to reach
    Int ->
    -- | Initial 'PosState' to use
    PosState s ->
    -- | See the description of the function
    (Maybe String, PosState s)
  reachOffset o pst =
    (Nothing, reachOffsetNoLine o pst)

  -- | A version of 'reachOffset' that may be faster because it doesn't need
  -- to fetch the line at which the given offset is located.
  --
  -- The default implementation is this:
  --
  -- > reachOffsetNoLine o pst =
  -- >   snd (reachOffset o pst)
  --
  -- __Note__: the type signature of the function was changed in version
  -- /8.0.0/.
  --
  -- @since 7.0.0
  reachOffsetNoLine ::
    -- | Offset to reach
    Int ->
    -- | Initial 'PosState' to use
    PosState s ->
    -- | Reached source position and updated state
    PosState s
  reachOffsetNoLine o pst =
    snd (reachOffset o pst)

  -- | Like 'reachOffsetNoLine', but also return the position where the
  -- input before the offset ends.
  --
  -- The default implementation returns the position at the offset, which
  -- is right for streams of characters. A stream of tokens that leaves out
  -- the white space between them should return the end of the token
  -- before the offset instead.
  --
  -- @since 10.0.0
  reachOffsetEnd ::
    -- | Offset to reach
    Int ->
    -- | Initial 'PosState' to use
    PosState s ->
    -- | End of the input before the offset and updated state
    (SourcePos, PosState s)
  reachOffsetEnd o pst = (pstateSourcePos pst', pst')
    where
      pst' = reachOffsetNoLine o pst

instance TraversableStream String where
  -- NOTE Do not eta-reduce these (breaks inlining)
  reachOffset o pst =
    reachOffset' splitAt Data.List.foldl' id id ('\n', '\t') charInc o pst
  reachOffsetNoLine o pst =
    reachOffsetNoLine' splitAt Data.List.foldl' ('\n', '\t') charInc o pst

instance TraversableStream B.ByteString where
  -- NOTE Do not eta-reduce these (breaks inlining)
  reachOffset o pst =
    reachOffset'
      B.splitAt
      B.foldl'
      B8.unpack
      (chr . fromIntegral)
      (10, 9)
      byteInc
      o
      pst
  reachOffsetNoLine o pst =
    reachOffsetNoLine' B.splitAt B.foldl' (10, 9) byteInc o pst

instance TraversableStream BL.ByteString where
  -- NOTE Do not eta-reduce these (breaks inlining)
  reachOffset o pst =
    reachOffset'
      splitAtBL
      BL.foldl'
      BL8.unpack
      (chr . fromIntegral)
      (10, 9)
      byteInc
      o
      pst
  reachOffsetNoLine o pst =
    reachOffsetNoLine' splitAtBL BL.foldl' (10, 9) byteInc o pst

instance TraversableStream T.Text where
  -- NOTE Do not eta-reduce (breaks inlining of reachOffset').
  reachOffset o pst =
    reachOffset' T.splitAt T.foldl' T.unpack id ('\n', '\t') charInc o pst
  reachOffsetNoLine o pst =
    reachOffsetNoLine' T.splitAt T.foldl' ('\n', '\t') charInc o pst

instance TraversableStream TL.Text where
  -- NOTE Do not eta-reduce (breaks inlining of reachOffset').
  reachOffset o pst =
    reachOffset' splitAtTL TL.foldl' TL.unpack id ('\n', '\t') charInc o pst
  reachOffsetNoLine o pst =
    reachOffsetNoLine' splitAtTL TL.foldl' ('\n', '\t') charInc o pst

-- | @since 10.0.0
instance TraversableStream (S.Seq Char) where
  -- NOTE Do not eta-reduce (breaks inlining of reachOffset').
  reachOffset o pst =
    reachOffset'
      S.splitAt
      Data.List.foldl'
      toList
      id
      ('\n', '\t')
      charInc
      o
      pst
  reachOffsetNoLine o pst =
    reachOffsetNoLine' S.splitAt Data.List.foldl' ('\n', '\t') charInc o pst

----------------------------------------------------------------------------
-- Helpers

-- | An internal helper state type combining a difference 'String' and an
-- unboxed 'SourcePos'.
data St = St {-# UNPACK #-} !SourcePos ShowS

-- | A helper definition to facilitate defining 'reachOffset' for various
-- stream types.
reachOffset' ::
  forall s.
  Stream s =>
  -- | How to split the input stream at a given offset
  (Int -> s -> (Tokens s, s)) ->
  -- | How to fold over the input stream
  (forall b. (b -> Token s -> b) -> b -> Tokens s -> b) ->
  -- | How to convert a chunk of the input stream into a 'String'
  (Tokens s -> String) ->
  -- | How to convert a token into a 'Char'
  (Token s -> Char) ->
  -- | Newline token and tab token
  (Token s, Token s) ->
  -- | Update column position for a token
  (Token s -> Pos -> Pos) ->
  -- | Offset to reach
  Int ->
  -- | Initial 'PosState' to use
  PosState s ->
  -- | Line at which 'SourcePos' is located, updated 'PosState'
  (Maybe String, PosState s)
reachOffset'
  splitAt'
  foldl''
  fromToks
  fromTok
  (newlineTok, tabTok)
  columnIncrement
  o
  PosState{..} =
    ( Just $ case expandTab pstateTabWidth
        . addPrefix
        . f
        . fromToks
        . fst
        $ takeWhile_ (/= newlineTok) post of
        "" -> "<empty line>"
        xs -> xs,
      PosState
        { pstateInput = post,
          pstateOffset = max pstateOffset o,
          pstateSourcePos = spos,
          pstateTabWidth = pstateTabWidth,
          pstateLinePrefix =
            if sameLine
              then -- NOTE We don't use difference lists here because it's
                -- desirable for 'PosState' to be an instance of 'Eq' and
                -- 'Show'. So we just do appending here. Fortunately several
                -- parse errors on the same line should be relatively rare.
                pstateLinePrefix ++ f ""
              else f "",
          pstateLayout = pstateLayout
        }
    )
    where
      addPrefix xs =
        if sameLine
          then pstateLinePrefix ++ xs
          else xs
      sameLine = sourceLine spos == sourceLine pstateSourcePos
      (pre, post) = splitAt' (o - pstateOffset) pstateInput
      St spos f = foldl'' go (St pstateSourcePos id) pre
      go (St apos g) ch =
        let SourcePos n l c = apos
            c' = unPos c
            w = unPos pstateTabWidth
         in if
              | ch == newlineTok ->
                  St
                    (SourcePos n (l <> pos1) pos1)
                    id
              | ch == tabTok ->
                  St
                    (SourcePos n l (mkPos $ c' + w - ((c' - 1) `rem` w)))
                    (g . (fromTok ch :))
              | otherwise ->
                  St
                    (SourcePos n l (columnIncrement ch c))
                    (g . (fromTok ch :))
{-# INLINE reachOffset' #-}

-- | Like 'reachOffset'' but for 'reachOffsetNoLine'.
reachOffsetNoLine' ::
  forall s.
  Stream s =>
  -- | How to split the input stream at a given offset
  (Int -> s -> (Tokens s, s)) ->
  -- | How to fold over the input stream
  (forall b. (b -> Token s -> b) -> b -> Tokens s -> b) ->
  -- | Newline token and tab token
  (Token s, Token s) ->
  -- | Update column position for a token
  (Token s -> Pos -> Pos) ->
  -- | Offset to reach
  Int ->
  -- | Initial 'PosState' to use
  PosState s ->
  -- | Updated 'PosState'
  PosState s
reachOffsetNoLine'
  splitAt'
  foldl''
  (newlineTok, tabTok)
  columnIncrement
  o
  PosState{..} =
    ( PosState
        { pstateInput = post,
          pstateOffset = max pstateOffset o,
          pstateSourcePos = spos,
          pstateTabWidth = pstateTabWidth,
          pstateLinePrefix = pstateLinePrefix,
          pstateLayout = pstateLayout
        }
    )
    where
      spos = foldl'' go pstateSourcePos pre
      (pre, post) = splitAt' (o - pstateOffset) pstateInput
      go (SourcePos n l c) ch =
        let c' = unPos c
            w = unPos pstateTabWidth
         in if
              | ch == newlineTok ->
                  SourcePos n (l <> pos1) pos1
              | ch == tabTok ->
                  SourcePos n l (mkPos $ c' + w - ((c' - 1) `rem` w))
              | otherwise ->
                  SourcePos n l (columnIncrement ch c)
{-# INLINE reachOffsetNoLine' #-}

-- | Like 'BL.splitAt' but accepts the index as an 'Int'.
splitAtBL :: Int -> BL.ByteString -> (BL.ByteString, BL.ByteString)
splitAtBL n = BL.splitAt (fromIntegral n)
{-# INLINE splitAtBL #-}

-- | Like 'TL.splitAt' but accepts the index as an 'Int'.
splitAtTL :: Int -> TL.Text -> (TL.Text, TL.Text)
splitAtTL n = TL.splitAt (fromIntegral n)
{-# INLINE splitAtTL #-}

-- | @stringPretty s@ returns a pretty representation of the string @s@. This
-- is used when printing string tokens in error messages.
stringPretty :: NonEmpty Char -> String
stringPretty (x :| []) = charPretty x
stringPretty ('\r' :| "\n") = "crlf newline"
stringPretty xs = '"' : foldr f "\"" (NE.toList xs)
  where
    f ch rest =
      case charPretty' ch of
        Nothing -> ch : rest
        Just pretty -> '<' : pretty <> ('>' : rest)

-- | @charPretty ch@ returns a user-friendly string representation of the
-- given character @ch@, suitable for use in error messages.
charPretty :: Char -> String
charPretty ' ' = "space"
charPretty ch = fromMaybe ("'" <> [ch] <> "'") (charPretty' ch)

-- | If the given character has a pretty representation, return that,
-- otherwise 'Nothing'. This is an internal helper.
charPretty' :: Char -> Maybe String
charPretty' = \case
  '\NUL' -> Just "null"
  '\SOH' -> Just "start of heading"
  '\STX' -> Just "start of text"
  '\ETX' -> Just "end of text"
  '\EOT' -> Just "end of transmission"
  '\ENQ' -> Just "enquiry"
  '\ACK' -> Just "acknowledge"
  '\BEL' -> Just "bell"
  '\BS' -> Just "backspace"
  '\t' -> Just "tab"
  '\n' -> Just "newline"
  '\v' -> Just "vertical tab"
  '\f' -> Just "form feed"
  '\r' -> Just "carriage return"
  '\SO' -> Just "shift out"
  '\SI' -> Just "shift in"
  '\DLE' -> Just "data link escape"
  '\DC1' -> Just "device control one"
  '\DC2' -> Just "device control two"
  '\DC3' -> Just "device control three"
  '\DC4' -> Just "device control four"
  '\NAK' -> Just "negative acknowledge"
  '\SYN' -> Just "synchronous idle"
  '\ETB' -> Just "end of transmission block"
  '\CAN' -> Just "cancel"
  '\EM' -> Just "end of medium"
  '\SUB' -> Just "substitute"
  '\ESC' -> Just "escape"
  '\FS' -> Just "file separator"
  '\GS' -> Just "group separator"
  '\RS' -> Just "record separator"
  '\US' -> Just "unit separator"
  '\DEL' -> Just "delete"
  '\160' -> Just "non-breaking space"
  _ -> Nothing

-- | Replace tab characters with the given number of spaces.
expandTab ::
  Pos ->
  String ->
  String
expandTab w' = go 0 0
  where
    go _ 0 [] = []
    go !i 0 ('\t' : xs) = go i (w - (i `rem` w)) xs
    go !i 0 (x : xs) = x : go (i + Unicode.charLength x) 0 xs
    go !i n xs = ' ' : go (i + 1) (n - 1) xs
    w = unPos w'

-- | Return updated column position that corresponds to the given 'Char'.
charInc :: Char -> Pos -> Pos
charInc ch c
  | ch >= ' ' && ch < '\DEL' = c <> pos1
  | otherwise =
      case Unicode.charLength ch of
        0 -> c
        2 -> c <> pos1 <> pos1
        _ -> c <> pos1

-- | Return updated column position that corresponds to the given 'Word8'.
byteInc :: Word8 -> Pos -> Pos
byteInc w c
  | w < 0x20 -- C0 control chars
      || (w >= 0x7f && w < 0xa0) -- DEL and C1 control chars
      || w == 0xad = -- soft hyphen
      c
  | otherwise = c <> pos1
