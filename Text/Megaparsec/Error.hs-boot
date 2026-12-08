{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE Safe #-}

module Text.Megaparsec.Error
  ( ParseError,
  )
where

import Data.Kind (Type)

type role ParseError nominal nominal

type ParseError :: Type -> Type -> Type
data ParseError s e
