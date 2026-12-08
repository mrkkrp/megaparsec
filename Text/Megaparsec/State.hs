{-# LANGUAGE Safe #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
-- Module      :  Text.Megaparsec.State
-- Copyright   :  © 2015–present Megaparsec contributors
--                © 2007 Paolo Martini
--                © 1999–2001 Daan Leijen
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Definition of Megaparsec's 'State'.
--
-- @since 6.5.0
module Text.Megaparsec.State
  ( State (..),
    initialState,
    PosState (..),
    initialPosState,
    Layout (..),
  )
where

import Control.DeepSeq (NFData)
import Data.Data (Data)
import GHC.Generics

import {-# SOURCE #-} Text.Megaparsec.Error (ParseError)
import Text.Megaparsec.Pos

-- | This is Megaparsec's state, parametrized over the stream type @s@ and
-- the custom error component type @e@.
data State s e = State
  { -- | The rest of the input to process
    stateInput :: s,
    -- | Number of processed tokens so far
    --
    -- @since 7.0.0
    stateOffset :: {-# UNPACK #-} !Int,
    -- | State that is used for line\/column calculation
    --
    -- @since 7.0.0
    statePosState :: PosState s,
    -- | Collection of “delayed” 'ParseError's in reverse order. This means
    -- that the last registered error is the first element of the list.
    --
    -- @since 8.0.0
    stateParseErrors :: [ParseError s e]
  }
  deriving (Generic)

deriving instance
  ( Show (ParseError s e),
    Show s
  ) =>
  Show (State s e)

deriving instance
  ( Eq (ParseError s e),
    Eq s
  ) =>
  Eq (State s e)

deriving instance
  ( Data e,
    Data (ParseError s e),
    Data s
  ) =>
  Data (State s e)

instance (NFData s, NFData (ParseError s e)) => NFData (State s e)

-- | Given the name of the source file and the input, construct the initial
-- state for a parser.
--
-- @since 9.6.0
initialState ::
  -- | Name of the file the input is coming from
  FilePath ->
  -- | Input
  s ->
  State s e
initialState name s =
  State
    { stateInput = s,
      stateOffset = 0,
      statePosState = initialPosState name s,
      stateParseErrors = []
    }

-- | A special kind of state that is used to calculate line\/column
-- positions on demand.
--
-- @since 7.0.0
data PosState s = PosState
  { -- | The rest of the input to process
    pstateInput :: s,
    -- | Offset corresponding to the beginning of 'pstateInput'
    pstateOffset :: !Int,
    -- | Source position corresponding to the beginning of 'pstateInput'
    pstateSourcePos :: !SourcePos,
    -- | Tab width to use for column calculation
    pstateTabWidth :: Pos,
    -- | Prefix to prepend to the offending line
    pstateLinePrefix :: String,
    -- | Context of indentation-sensitive parsing
    --
    -- @since 10.0.0
    pstateLayout :: !Layout
  }
  deriving (Show, Eq, Data, Generic)

instance NFData s => NFData (PosState s)

-- | Given the name of the source file and the input, construct the initial
-- positional state.
--
-- @since 9.6.0
initialPosState ::
  -- | Name of the file the input is coming from
  FilePath ->
  -- | Input
  s ->
  PosState s
initialPosState name s =
  PosState
    { pstateInput = s,
      pstateOffset = 0,
      pstateSourcePos = initialPos name,
      pstateTabWidth = defaultTabWidth,
      pstateLinePrefix = "",
      pstateLayout = Layout 0 0 0
    }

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
