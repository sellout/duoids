{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE Trustworthy #-}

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

import safe "base" Data.Eq (Eq)
import safe "base" Data.Foldable (Foldable)
import safe "base" Data.Functor (Functor)
import safe "base" Data.Kind (Type)
import safe "base" Data.Monoid (Monoid)
import safe "base" Data.Ord (Ord)
import safe "base" Data.Semigroup (Semigroup)
import safe "base" Data.Traversable (Traversable)
import safe "base" GHC.Generics (Generic, Generic1)
import safe "base" Text.Read (Read)
import safe "base" Text.Show (Show)
import "newtype" Control.Newtype (Newtype)
import safe "base" Prelude
  ( Bounded,
    Enum,
    Floating,
    Fractional,
    Integral,
    Num,
    Real,
    RealFloat,
    RealFrac,
  )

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
  deriving newtype
    ( -- | @since 99999
      Bounded,
      -- | @since 99999
      Enum,
      -- | @since 99999
      Floating,
      -- | @since 99999
      Fractional,
      -- | @since 99999
      Integral,
      -- | @since 99999
      Monoid,
      -- | @since 99999
      Num,
      -- | @since 99999
      Real,
      -- | @since 99999
      RealFloat,
      -- | @since 99999
      RealFrac,
      -- | @since 99999
      Semigroup
    )

-- | @since 99999
instance Newtype (Comm a) a
