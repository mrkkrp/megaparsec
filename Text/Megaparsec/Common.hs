{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- |
-- Module      :  Text.Megaparsec.Common
-- Copyright   :  © 2018–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Common token combinators. This module is not public; the functions from
-- it are re-exported in "Text.Megaparsec.Byte" and "Text.Megaparsec.Char".
--
-- @since 7.0.0
module Text.Megaparsec.Common
  ( string,
    stringBy,
  )
where

import Data.Proxy

import Text.Megaparsec

-- | A synonym for 'chunk'.
string :: MonadParsec e s m => Tokens s -> m (Tokens s)
string = chunk
{-# INLINE string #-}

-- | A version of 'string' that compares tokens after mapping them with the
-- given function.
stringBy ::
  forall e s m t.
  (MonadParsec e s m, Token s ~ t) =>
  (t -> t) ->
  Tokens s ->
  m (Tokens s)
stringBy f tts = tokens (const matches) tts
  where
    pxy = Proxy :: Proxy s
    expected = f <$> chunkToTokens pxy tts
    matches x = foldr g null (chunkToTokens pxy x) expected
    g t k (e : es) = f t == e && k es
    g _ _ [] = False
{-# INLINE stringBy #-}
