{-# LANGUAGE RoleAnnotations #-}

module Text.Megaparsec.Internal
  ( Reply,
  )
where

import Data.Kind (Type)

type role Reply nominal nominal representational

type Reply :: Type -> Type -> Type -> Type
data Reply e s a
