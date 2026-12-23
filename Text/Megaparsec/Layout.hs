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
-- Indentation-sensitive parsing with the offside rule that Landin
-- introduced in [The Next 700 Programming
-- Languages](https://doi.org/10.1145/365230.365257).
--
-- Wrap every token parser in 'onside' and consume the white space after
-- tokens, newlines included, with a single space consumer:
--
-- > lexeme = L.lexeme sc . Layout.onside
-- > symbol = lexeme . string
--
-- An 'item' is a construct whose tokens must start to the right of its
-- first token when they begin a line, and a 'block' is a sequence of items
-- aligned at one column. A token that violates the rule is reported as
-- unexpected, with the 'Indentation' it should have as an expected item.
-- Columns are counted with 'pstateTabWidth'; to reject tabs, do not accept
-- them in the space consumer.
--
-- Since 'onside' checks the rule before every token, items naturally
-- continue on more indented lines, blocks may start in the middle of a
-- line, and a block ends as soon as an item is not followed by a line
-- starting at the block's column.
--
-- As an example, consider this Python-style grammar:
--
-- > program = sc *> Layout.block stmt <* eof
-- >
-- > stmt =
-- >   choice
-- >     [ If
-- >         <$> (keyword "if" *> expr <* symbol ":")
-- >         <*> suite
-- >         <*> optional (Layout.clause elseClause),
-- >       simple
-- >     ]
-- >
-- > suite = do
-- >   b <- Layout.atLineStart
-- >   if b then Layout.block stmt else pure <$> simple
-- >
-- > elseClause = keyword "else" *> symbol ":" *> suite
--
-- Here, a suite is a block when it starts on a new line and a simple
-- statement otherwise. Since 'block' parses every statement as an item, a
-- suite on a new line must be indented past its @if@, while 'clause' lets
-- @else@ begin a line at the column of its @if@.
--
-- This module is intended to be imported qualified:
--
-- > import qualified Text.Megaparsec.Layout as Layout
--
-- @since 10.0.0
module Text.Megaparsec.Layout
  ( onside,
    item,
    block,
    clause,
    exempt,
    atLineStart,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as E

import Text.Megaparsec
import Text.Megaparsec.State (Layout (..))

-- | Parse a token, checking the offside rule before it and recording where
-- it ends.
onside :: (TraversableStream s, MonadParsec e s m) => m a -> m a
onside p = indented *> p <* updateLastLine
{-# INLINE onside #-}

-- | Parse an item: its tokens that begin a line must start to the right of
-- its first token.
item :: (TraversableStream s, MonadParsec e s m) => m a -> m a
item p = do
  o <- getOffset
  pst <- locate
  offside o pst
  enter o (columnOf pst) p
{-# INLINE item #-}

-- | Parse one or more items aligned at the column of the first one. This
-- function wraps its argument parser in 'item'.
block ::
  (TraversableStream s, MonadParsec e s m) => m a -> m (NonEmpty a)
block p = do
  o <- getOffset
  pst <- locate
  offside o pst
  let col = columnOf pst
      next = do
        o' <- getOffset
        pst' <- locate
        aligned col pst'
        offside o' pst'
        enter o' col p
  (:|) <$> enter o col p <*> many next
{-# INLINE block #-}

-- | Parse a clause of the current item, such as @else@, whose first token
-- may begin a line at the item's column.
clause :: (TraversableStream s, MonadParsec e s m) => m a -> m a
clause p = do
  o <- getOffset
  col <- columnOf <$> locate
  let f l = if layoutReference l == col then l{layoutItemStart = o} else l
  within f p
{-# INLINE clause #-}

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
-- offside rule, locating the token only when the rule can fail.
indented :: (TraversableStream s, MonadParsec e s m) => m ()
indented = do
  st <- getParserState
  let Layout ref start _ = pstateLayout (statePosState st)
      o = stateOffset st
  if ref < 1 || o == start
    then pure ()
    else locate >>= offside o
{-# INLINE indented #-}

-- | Fail without consuming input unless the token at the given offset,
-- located in the 'PosState', satisfies the offside rule.
offside ::
  (TraversableStream s, MonadParsec e s m) => Int -> PosState s -> m ()
offside o pst
  | unPos line > lastLine && unPos col <= ref && o /= start,
    Just (t, _) <- take1_ (pstateInput pst) =
      misindented t (IndentationGreaterThan (mkPos ref))
  | otherwise = pure ()
  where
    Layout ref start lastLine = pstateLayout pst
    SourcePos _ line col = pstateSourcePos pst
{-# INLINE offside #-}

-- | Run an item that starts at the given offset and column.
enter :: MonadParsec e s m => Int -> Int -> m a -> m a
enter o col =
  within (\l -> l{layoutReference = col, layoutItemStart = o})
{-# INLINE enter #-}

-- | Remember the line on which the last token ended. The position is
-- reached strictly because 'indented' does not always force it.
updateLastLine :: (TraversableStream s, MonadParsec e s m) => m ()
updateLastLine = do
  st <- getParserState
  let !pst = reachOffsetNoLine (stateOffset st) (statePosState st)
      line = unPos (sourceLine (pstateSourcePos pst))
      !pst' = pst{pstateLayout = (pstateLayout pst){layoutLastLine = line}}
  setParserState st{statePosState = pst'}
{-# INLINE updateLastLine #-}

-- | Succeed if the token at the located 'PosState' begins a line at the
-- given column.
aligned ::
  (TraversableStream s, MonadParsec e s m) => Int -> PosState s -> m ()
aligned col pst =
  let SourcePos _ line c = pstateSourcePos pst
   in case take1_ (pstateInput pst) of
        Just (t, _)
          | unPos line > layoutLastLine (pstateLayout pst) ->
              if unPos c == col
                then pure ()
                else misindented t (IndentationEqualTo (mkPos col))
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

-- | Column of a located 'PosState'.
columnOf :: PosState s -> Int
columnOf = unPos . sourceColumn . pstateSourcePos
{-# INLINE columnOf #-}

-- | Reach the current offset in the 'PosState' and return it.
locate :: (TraversableStream s, MonadParsec e s m) => m (PosState s)
locate = do
  st <- getParserState
  let pst = reachOffsetNoLine (stateOffset st) (statePosState st)
  pst <$ setParserState st{statePosState = pst}
{-# INLINE locate #-}

-- | Fail without consuming input, reporting the token as unexpected and
-- the given indentation as expected.
misindented :: MonadParsec e s m => Token s -> ErrorIndentation -> m a
misindented t i =
  failure (Just (Tokens (t :| []))) (E.singleton (Indentation i))
{-# INLINEABLE misindented #-}
