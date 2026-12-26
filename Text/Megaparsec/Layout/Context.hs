{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE Safe #-}

-- |
-- Module      :  Text.Megaparsec.Layout.Context
-- Copyright   :  © 2026–present Megaparsec contributors
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- The context of indentation-sensitive parsing, defined apart so that
-- "Text.Megaparsec.Pos" can use it in 'Text.Megaparsec.Pos.PosState'
-- without exporting it. This module is not public; "Text.Megaparsec.State"
-- re-exports 'Layout'.
module Text.Megaparsec.Layout.Context
  ( Layout (..),
  )
where

import Control.DeepSeq
import Data.Data (Data)
import GHC.Generics

-- | Context of indentation-sensitive parsing that "Text.Megaparsec.Layout"
-- maintains.
--
-- @since 10.0.0
data Layout = Layout
  { -- | Column that a token beginning a line must exceed, unless it is the
    -- first token of the current item
    layoutReference :: {-# UNPACK #-} !Int,
    -- | Offset of the first token of the current item
    layoutItemStart :: {-# UNPACK #-} !Int,
    -- | Line on which the last token ended
    layoutLastLine :: {-# UNPACK #-} !Int
  }
  deriving (Show, Eq, Data, Generic)

instance NFData Layout
