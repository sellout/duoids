{-# LANGUAGE Safe #-}

-- |
-- Copyright: 2024 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- Commutative `Monad`s.
--
-- @since 99999
module Control.Monad.Commutative
  ( Commutative (Commutative),
    getCommutative,
  )
where

import "base" Control.Applicative (Applicative, pure, (<*>))
import "base" Control.Category ((.))
import "base" Control.Monad (Monad, ap, return, (>>=))
import "base" Control.Monad.Fail (MonadFail)
import "base" Control.Monad.Fail qualified as Base (fail)
import "base" Control.Monad.Fix (MonadFix)
import "base" Control.Monad.Fix qualified as Base (mfix)
import "base" Data.Eq (Eq)
import "base" Data.Foldable (Foldable)
import "base" Data.Function (($))
import "base" Data.Functor (Functor)
import "base" Data.Functor.Classes (Eq1, liftEq)
import "base" Data.Kind (Type)
import "base" Data.Ord (Ord)
import "base" Data.Traversable (Traversable)
import "base" GHC.Generics (Generic, Generic1)
import "base" Text.Read (Read)
import "base" Text.Show (Show)

-- | Commutative `Monad`s form a `Control.Duoidal.Duoidal` functor with
--   themselves.
--
--   You can use this with @DerivingVia@ to create instances for your own
--   commutative `Monad`s.
--
--   For existing types, instances for types in base should be available in
--   "Control.Duoidal", but those for other packages may not exist. For those
--   that don’t, you can
--
-- 1. wrap the type in `Commutative` when you need the instance,
-- 2. define orphan instances that look like the instances for `Commutative`, or
-- 3. use the provided operations (like `Control.Duoidal.commutativeAp`)
--    directly.
--
--   Some examples of commutative monads:
-- - those isomorphic to `Data.Functor.Identity.Identity` (many newtypes fall
--   into this bucket)
-- - reader (@->@)
-- - `Data.Maybe.Maybe`
-- - `Data.Proxy.Proxy`
--
--   You can also wrap types that already have `Control.Duoidal.Duoidal`
--   instances in `Commutative` as well (as long as they have an unwrapped
--   `Monad` instance). If their existing `Control.Duoidal.Duoidal` instance
--   isn’t the commutative one, the `Commutative` wrapper will give you the
--   commutative one. I don’t know if this one is correct, but if you have a
--   commutative writer (say,
--   @`Control.Monad.Trans.Writer.Writer` (`Data.Set.Set` `Data.Char.Char`)@),
--   wrapping it in `Commutative` would give you a `Control.Duoidal.Duoidal`
--   instance that behaves commutatively. However, @`Data.Set.Set` a@ should
--   already have a commutative `Data.Duoid.Duoid` instance, so I don’t think it
--   actually buys you anything.
--
--  __NB__: Don’t use this newtype to turn a non-commutative `Monad` into a
--          duoid.
--
-- - moved from "Control.Duoidal" in 99999
--
-- @since 0.0.1
type Commutative :: forall {k}. (k -> Type) -> k -> Type
newtype Commutative f a = Commutative
  { -- | Unwraps a `Commutative`.
    --
    -- - moved from "Control.Duoidal" in 99999
    --
    -- @since 0.0.1
    getCommutative :: f a
  }
  deriving stock
    ( -- |
      --
      -- - moved from "Control.Duoidal" in 99999
      --
      -- @since 0.0.1
      Eq,
      -- |
      --
      -- - moved from "Control.Duoidal" in 99999
      --
      -- @since 0.0.1
      Foldable,
      -- |
      --
      -- - moved from "Control.Duoidal" in 99999
      --
      -- @since 0.0.1
      Functor,
      -- | @since 99999
      Generic,
      -- | @since 99999
      Generic1,
      -- |
      --
      -- - moved from "Control.Duoidal" in 99999
      --
      -- @since 0.0.1
      Ord,
      -- |
      --
      -- - moved from "Control.Duoidal" in 99999
      --
      -- @since 0.0.1
      Read,
      -- |
      --
      -- - moved from "Control.Duoidal" in 99999
      --
      -- @since 0.0.1
      Show,
      -- |
      --
      -- - moved from "Control.Duoidal" in 99999
      --
      -- @since 0.0.1
      Traversable
    )

-- | @since 99999
instance (Eq1 f) => Eq1 (Commutative f) where
  liftEq r (Commutative a) (Commutative b) = liftEq r a b

-- |
--
-- - moved from "Control.Duoidal" in 99999
--
-- @since 0.1.0
instance (Monad f) => Applicative (Commutative f) where
  pure = Commutative . return
  Commutative f <*> Commutative a = Commutative $ ap f a

-- |
--
-- - moved from "Control.Duoidal" in 99999
--
-- @since 0.1.0
instance (Monad f) => Monad (Commutative f) where
  Commutative a >>= f = Commutative $ a >>= getCommutative . f

-- | @since 99999
instance (MonadFail f) => MonadFail (Commutative f) where
  fail = Commutative . Base.fail

-- | @since 99999
instance (MonadFix f) => MonadFix (Commutative f) where
  mfix f = Commutative . Base.mfix $ getCommutative . f
