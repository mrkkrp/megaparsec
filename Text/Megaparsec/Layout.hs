{-# LANGUAGE Safe #-}

-- |
-- Module      :  Text.Megaparsec.Layout
-- Copyright   :  © 2026–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Indentation-sensitive parsing with the offside rule.
--
-- An /item/ is a construct whose tokens must start to the right of its
-- first token when they begin a line, and a /block/ is a sequence of items
-- aligned at one column. Since 'lexeme' checks the rule before every token,
-- items continue on more indented lines, blocks may start in the middle of
-- a line, and a block ends as soon as the next token is not at its column:
--
-- > stmt =
-- >   choice
-- >     [ If <$> (keyword "if" *> expr <* symbol ":") <*> block stmt,
-- >       Assign <$> identifier <* symbol "=" <*> expr
-- >     ]
--
-- Parse every token with 'lexeme', using a single space consumer that also
-- consumes newlines. A token that violates the rule is reported as
-- unexpected, with the indentation it should have as an expected item.
-- Columns are counted with 'pstateTabWidth'; to reject tabs, do not accept
-- them in the space consumer.
--
-- This module is intended to be imported qualified:
--
-- > import qualified Text.Megaparsec.Layout as Layout
--
-- @since 10.0.0
module Text.Megaparsec.Layout
  ( lexeme,
    symbol,
    item,
    block,
    exempt,
    atLineStart,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as E

import Text.Megaparsec
import Text.Megaparsec.State (Layout (..))

-- | Check the offside rule, run the parser, and consume the white space
-- after it.
lexeme ::
  (TraversableStream s, MonadParsec e s m) =>
  -- | How to consume white space after the lexeme, newlines included
  m () ->
  -- | How to parse the lexeme
  m a ->
  m a
lexeme sc p = offside *> p <* settle <* sc
{-# INLINE lexeme #-}

-- | A 'lexeme' that matches the given chunk.
symbol ::
  (TraversableStream s, MonadParsec e s m) =>
  -- | How to consume white space after the lexeme, newlines included
  m () ->
  -- | Chunk to match
  Tokens s ->
  m (Tokens s)
symbol sc = lexeme sc . chunk
{-# INLINE symbol #-}

-- | Parse an item: its tokens that begin a line must start to the right of
-- its first token.
item :: (TraversableStream s, MonadParsec e s m) => m a -> m a
item p = do
  offside
  o <- getOffset
  col <- column
  within (\l -> l{layoutReference = col, layoutItemStart = o}) p
{-# INLINE item #-}

-- | Parse one or more items aligned at the column of the first one.
--
-- The block ends when the next token does not begin a line, begins a line
-- at another column, or the input ends.
block :: (TraversableStream s, MonadParsec e s m) => m a -> m [a]
block p = do
  col <- column
  (:) <$> item p <*> many (aligned col *> item p)
{-# INLINE block #-}

-- | Parse without the offside rule of the enclosing items, as between
-- brackets.
exempt :: MonadParsec e s m => m a -> m a
exempt = within (\l -> l{layoutReference = 0})
{-# INLINE exempt #-}

-- | Whether the next token begins a line.
atLineStart :: (TraversableStream s, MonadParsec e s m) => m Bool
atLineStart = do
  pst <- locate
  pure $
    unPos (sourceLine (pstateSourcePos pst))
      > layoutLastLine (pstateLayout pst)
{-# INLINE atLineStart #-}

----------------------------------------------------------------------------
-- Helpers

-- | Fail without consuming input unless the next token satisfies the
-- offside rule.
offside :: (TraversableStream s, MonadParsec e s m) => m ()
offside = do
  o <- getOffset
  pst <- locate
  let Layout ref start lastLine = pstateLayout pst
      SourcePos _ line col = pstateSourcePos pst
  case take1_ (pstateInput pst) of
    Just (t, _)
      | unPos line > lastLine && unPos col <= ref && o /= start ->
          misindented t ("greater than " ++ show ref)
    _ -> pure ()
{-# INLINE offside #-}

-- | Remember the line on which the last token ended.
settle :: (TraversableStream s, MonadParsec e s m) => m ()
settle = updateParserState $ \st ->
  let pst = reachOffsetNoLine (stateOffset st) (statePosState st)
      line = unPos (sourceLine (pstateSourcePos pst))
   in st
        { statePosState =
            pst{pstateLayout = (pstateLayout pst){layoutLastLine = line}}
        }
{-# INLINE settle #-}

-- | Succeed if the next token begins a line at the given column.
aligned :: (TraversableStream s, MonadParsec e s m) => Int -> m ()
aligned col = do
  pst <- locate
  let SourcePos _ line c = pstateSourcePos pst
  case take1_ (pstateInput pst) of
    Just (t, _)
      | unPos line > layoutLastLine (pstateLayout pst) ->
          if unPos c == col
            then pure ()
            else misindented t ("equal to " ++ show col)
    _ -> empty
{-# INLINE aligned #-}

-- | Run a parser with a modified layout, restoring the reference
-- afterwards.
within :: MonadParsec e s m => (Layout -> Layout) -> m a -> m a
within f p = do
  Layout ref start _ <- pstateLayout . statePosState <$> getParserState
  modifyLayout f
  r <- observing p
  modifyLayout (\l -> l{layoutReference = ref, layoutItemStart = start})
  either parseError pure r
{-# INLINE within #-}

-- | Modify the layout.
modifyLayout :: MonadParsec e s m => (Layout -> Layout) -> m ()
modifyLayout f = updateParserState $ \st ->
  let pst = statePosState st
   in st{statePosState = pst{pstateLayout = f (pstateLayout pst)}}
{-# INLINE modifyLayout #-}

-- | Column of the next token.
column :: (TraversableStream s, MonadParsec e s m) => m Int
column = unPos . sourceColumn . pstateSourcePos <$> locate
{-# INLINE column #-}

-- | Reach the current offset in the 'PosState' and return it.
locate :: (TraversableStream s, MonadParsec e s m) => m (PosState s)
locate = do
  st <- getParserState
  let pst = reachOffsetNoLine (stateOffset st) (statePosState st)
  pst <$ setParserState st{statePosState = pst}
{-# INLINE locate #-}

-- | Fail without consuming input, reporting the token as unexpected and
-- the given indentation as expected.
misindented :: MonadParsec e s m => Token s -> String -> m a
misindented t expected =
  failure
    (Just (Tokens (t :| [])))
    (E.singleton (Label ('i' :| "ndentation " ++ expected)))
{-# INLINEABLE misindented #-}
