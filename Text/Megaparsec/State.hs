{-# LANGUAGE DataKinds #-}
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
import Data.Set (Set)
import Data.Set qualified as E
import GHC.Generics

import Text.Megaparsec.Error (ErrorItem, ParseError, Polarity (..))
import Text.Megaparsec.Layout.Context (Layout (..))
import Text.Megaparsec.Pos
import Text.Megaparsec.Stream (Token)

-- | This is Megaparsec's state, parametrized over the stream type @s@ and
-- the custom error component type @e@.
data State s e = State
  { -- | The rest of the input to process
    stateInput :: s,
    -- | Number of processed tokens so far
    --
    -- @since 7.0.0
    stateOffset :: {-# UNPACK #-} !Int,
    -- | State that is used for line\/column calculation and that keeps
    -- the 'Layout' context
    --
    -- @since 7.0.0
    statePosState :: PosState s,
    -- | Collection of “delayed” 'ParseError's in reverse order. This means
    -- that the last registered error is the first element of the list.
    --
    -- @since 8.0.0
    stateParseErrors :: [ParseError s e],
    -- | Items expected at 'stateOffset' by the parsers that have already
    -- run, to be included in a 'ParseError' reported there
    --
    -- @since 10.0.0
    stateHints :: Set (ErrorItem 'Expected (Token s))
  }
  deriving (Generic)

deriving instance
  ( Show (Token s),
    Show e,
    Show s
  ) =>
  Show (State s e)

deriving instance
  ( Eq (Token s),
    Eq e,
    Eq s
  ) =>
  Eq (State s e)

deriving instance
  ( Data s,
    Data (Token s),
    Ord (Token s),
    Data e,
    Ord e
  ) =>
  Data (State s e)

instance
  ( NFData s,
    NFData (Token s),
    NFData e
  ) =>
  NFData (State s e)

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
      stateParseErrors = [],
      stateHints = E.empty
    }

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
