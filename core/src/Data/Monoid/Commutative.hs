{-# LANGUAGE Safe #-}

-- |
-- Copyright: 2024 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- Commutative `Monoid`s.
--
-- @since 99999
module Data.Monoid.Commutative
  ( Comm (Comm),
  )
where

import "base" Data.Eq (Eq)
import "base" Data.Foldable (Foldable)
import "base" Data.Functor (Functor)
import "base" Data.Kind (Type)
import "base" Data.Ord (Ord)
import "base" Data.Traversable (Traversable)
import "base" GHC.Generics (Generic, Generic1)
import "base" Text.Read (Read)
import "base" Text.Show (Show)

-- | A commutative `Monoid` forms a `Data.Duoid.Duoid` with itself.
--
--  __NB__: Be careful not to wrap a non-commutative `Monoid` with this newtype.
--
-- - moved from "Data.Duoid" in 99999
--
-- @since 0.0.1
type Comm :: Type -> Type
newtype Comm a = Comm a
  deriving stock
    ( -- |
      --
      -- - moved from "Data.Duoid" in 99999
      --
      -- @since 0.0.1
      Eq,
      -- |
      --
      -- - moved from "Data.Duoid" in 99999
      --
      -- @since 0.0.1
      Foldable,
      -- |
      --
      -- - moved from "Data.Duoid" in 99999
      --
      -- @since 0.0.1
      Functor,
      -- | @since 99999
      Generic,
      -- | @since 99999
      Generic1,
      -- |
      --
      -- - moved from "Data.Duoid" in 99999
      --
      -- @since 0.0.1
      Ord,
      -- |
      --
      -- - moved from "Data.Duoid" in 99999
      --
      -- @since 0.0.1
      Read,
      -- |
      --
      -- - moved from "Data.Duoid" in 99999
      --
      -- @since 0.0.1
      Show,
      -- |
      --
      -- - moved from "Data.Duoid" in 99999
      --
      -- @since 0.0.1
      Traversable
    )
