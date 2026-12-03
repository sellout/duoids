{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE Trustworthy #-}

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

import safe "base" Control.Applicative (Alternative, Applicative, pure)
import safe "base" Control.Category ((.))
import safe "base" Control.Monad (Monad, MonadPlus, guard, (=<<))
import safe "base" Control.Monad.Fail (MonadFail)
import safe "base" Control.Monad.Fix (MonadFix)
import safe "base" Data.Eq (Eq, (==))
import safe "base" Data.Foldable (Foldable)
import safe "base" Data.Function (($))
import safe "base" Data.Functor (Functor)
import safe "base" Data.Functor.Classes
  ( Eq1,
    Ord1,
    Read1,
    Show1,
    liftCompare,
    liftEq,
    liftReadListPrec,
    liftReadListPrecDefault,
    liftReadPrec,
    liftShowsPrec,
  )
import safe "base" Data.Kind (Type)
import safe "base" Data.Monoid (Monoid)
import safe "base" Data.Ord (Ord, (>=))
import safe "base" Data.Semigroup (Semigroup)
import safe "base" Data.Traversable (Traversable)
import safe "base" GHC.Generics (Generic, Generic1)
import safe "base" Text.Read
  ( Lexeme (Ident, Punc),
    Read,
    lexP,
    parens,
    prec,
    reset,
  )
import safe "base" Text.Show (Show, showChar, showParen, showString)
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
  deriving newtype
    ( -- | @since 99999
      Alternative,
      -- |
      --
      -- - moved from "Control.Duoidal" in 99999
      --
      -- @since 0.1.0
      Applicative,
      -- |
      --
      -- - moved from "Control.Duoidal" in 99999
      --
      -- @since 0.1.0
      Monad,
      -- | @since 99999
      MonadFail,
      -- | @since 99999
      MonadFix,
      -- | @since 99999
      MonadPlus
    )

-- | @since 99999
instance (Eq1 f) => Eq1 (Commutative f) where
  liftEq r (Commutative a) (Commutative b) = liftEq r a b

-- | @since 99999
instance (Ord1 f) => Ord1 (Commutative f) where
  liftCompare c (Commutative a) (Commutative b) = liftCompare c a b

-- | Agrees with the `Read` instance.
--
-- >>> import "base" Data.Functor.Classes (readsPrec1)
-- >>> import "base" Data.Maybe (Maybe (Just))
-- >>> import "base" Data.Char (Char)
-- >>> import "base" Data.String (String)
-- >>> let s = "Commutative {getCommutative = Just 'a'}"
-- >>> readsPrec1 0 s :: [(Commutative Maybe Char, String)]
-- [(Commutative {getCommutative = Just 'a'},"")]
--
-- @since 99999
instance (Read1 f) => Read1 (Commutative f) where
  liftReadPrec rp rl =
    let expect l = guard . (l ==) =<< lexP
     in parens . prec 11 $ do
          expect $ Ident "Commutative"
          expect $ Punc "{"
          expect $ Ident "getCommutative"
          expect $ Punc "="
          a <- reset $ liftReadPrec rp rl
          expect $ Punc "}"
          pure $ Commutative a
  liftReadListPrec = liftReadListPrecDefault

-- | Agrees with the `Show` instance.
--
-- >>> import "base" Data.Functor.Classes (showsPrec1)
-- >>> import "base" Data.Maybe (Maybe (Just))
-- >>> showsPrec1 11 (Commutative (Just 'a')) ""
-- "(Commutative {getCommutative = Just 'a'})"
--
-- @since 99999
instance (Show1 f) => Show1 (Commutative f) where
  liftShowsPrec sp sl d (Commutative a) =
    showParen (d >= 11) $
      showString "Commutative {getCommutative = "
        . liftShowsPrec sp sl 0 a
        . showChar '}'

-- | @since 99999
instance Newtype (Commutative f a) (f a)
