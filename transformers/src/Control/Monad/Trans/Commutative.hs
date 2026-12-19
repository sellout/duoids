-- NOTE: barbies isn’t @Safe@, which allows us to use @DerivingVia@ and
--       @GeneralizedNewtypeDeriving@.
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE Trustworthy #-}

-- |
-- Copyright: 2026 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- @since 99999
module Control.Monad.Trans.Commutative
  ( CommutativeT (CommutativeT),
    getCommutativeT,
    lift,
    lower,
  )
where

import "barbies" Data.Functor.Transformer
  ( ApplicativeT,
    ConstraintsT,
    DistributiveT,
    FunctorT,
    MonadT,
    TraversableT,
    tdistribute,
    tembed,
    tlift,
    tmap,
    ttraverse,
  )
import safe "base" Control.Applicative (Alternative, Applicative, pure)
import safe "base" Control.Category ((.))
import safe "base" Control.Monad (Monad, MonadPlus, guard, (=<<))
import safe "base" Control.Monad.Fail (MonadFail)
import safe "base" Control.Monad.Fix (MonadFix)
import safe "base" Data.Eq (Eq, (==))
import safe "base" Data.Foldable (Foldable)
import safe "base" Data.Function (($))
import safe "base" Data.Functor (Functor, fmap)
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
import safe "duoids" Control.Duoidal
  ( Duoidal,
    DuoidalIO,
    LaxOrd1,
    Parallel,
    Sequential (Sequential),
    getSequential,
    liftLaxLE,
  )
import safe "duoids" Control.Duoidal qualified as Duoidal
import safe "duoids" Control.Monad.Commutative
  ( Commutative (Commutative),
    getCommutative,
  )
import "newtype" Control.Newtype (Newtype, over)
import safe "transformers" Control.Monad.Trans.Class (MonadTrans)
import safe "transformers" Control.Monad.Trans.Class qualified as MonadTrans
import safe "this" Control.Duoidal.Trans.Class
  ( DuoidalTrans,
    NormalTrans,
  )
import safe "this" Control.Duoidal.Trans.Class qualified as Trans
  ( lift,
  )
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

-- | Marks a transformer that preserves commutativity: whenever @m@ is a
--   commutative monad, so is @t m@. This doesn’t make the whole stack
--   commutative. For that, you want `Control.Monad.Commutative.Commutative`.
--
--   For example, @`CommutativeT` (`Control.Monad.Trans.Reader.ReaderT` r)
--   `System.IO.IO`@ is valid, even though `System.IO.IO` isn’t commutative.
--   However, @`Control.Monad.Commutative.Commutative`
--   (`Control.Monad.Trans.Reader.ReaderT` r `System.IO.IO`)@ is /not/ valid,
--   because that would require that `System.IO.IO` be commutative.
--
--   `Control.Monad.Trans.Maybe.MaybeT` and
--   `Control.Monad.Trans.Except.ExceptT` don’t preserve commutativity: a
--   failure skips the underlying effects that would follow it, so the order of
--   two actions can show in the result.
--
-- @since 99999
type CommutativeT ::
  forall {k}. ((k -> Type) -> k -> Type) -> (k -> Type) -> k -> Type
newtype CommutativeT t m a = CommutativeT
  { -- | Unwraps a `CommutativeT`.
    --
    -- @since 99999
    getCommutativeT :: t m a
  }
  deriving stock
    ( -- | @since 99999
      Eq,
      -- | @since 99999
      Foldable,
      -- | @since 99999
      Functor,
      -- | @since 99999
      Generic,
      -- | @since 99999
      Generic1,
      -- | @since 99999
      Ord,
      -- | @since 99999
      Read,
      -- | @since 99999
      Show,
      -- | @since 99999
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
      -- | @since 99999
      Applicative,
      -- | @since 99999
      Monad,
      -- | @since 99999
      MonadPlus
    )
  deriving newtype
    ( -- | @since 99999
      ApplicativeT,
      -- | @since 99999
      ConstraintsT,
      -- | @since 99999
      FunctorT
    )

-- | @since 99999
--
--  __WAIT__: This can be derived when we no longer support GHC 9.6, because
--            that version gives the derived `MonadTrans.lift` a redundant
--            @`Monad` m@ constraint.
instance (MonadTrans t) => MonadTrans (CommutativeT t) where
  lift = CommutativeT . MonadTrans.lift

-- | @since 99999
deriving via
  (Parallel (t (m :: Type -> Type) :: Type -> Type))
  instance
    (Functor (t m), Applicative (Parallel (t m))) =>
    Applicative (Parallel (CommutativeT t m))

-- | @since 99999
deriving via
  (Sequential (t (m :: Type -> Type) :: Type -> Type))
  instance
    (Functor (t m), Applicative (Sequential (t m))) =>
    Applicative (Sequential (CommutativeT t m))

-- | @since 99999
deriving via
  (Sequential (t (m :: Type -> Type) :: Type -> Type))
  instance
    (Functor (t m), Monad (Sequential (t m))) =>
    Monad (Sequential (CommutativeT t m))

-- | @since 99999
deriving via
  (Sequential (t (m :: Type -> Type) :: Type -> Type))
  instance
    (Functor (t m), MonadFail (Sequential (t m))) =>
    MonadFail (Sequential (CommutativeT t m))

-- | @since 99999
deriving via
  (Sequential (t (m :: Type -> Type) :: Type -> Type))
  instance
    (Functor (t m), MonadFix (Sequential (t m))) =>
    MonadFix (Sequential (CommutativeT t m))

-- | @since 99999
deriving newtype instance (DuoidalIO (t m)) => DuoidalIO (CommutativeT t m)

-- | @since 99999
instance (Duoidal.Normal (t m)) => Duoidal.Normal (CommutativeT t m)

-- | The order of @t m@.
--
-- @since 99999
instance (LaxOrd1 (t m)) => LaxOrd1 (CommutativeT t m) where
  liftLaxLE r (CommutativeT a) (CommutativeT b) = liftLaxLE r a b

-- | @since 99999
instance (Eq1 (t m)) => Eq1 (CommutativeT t m) where
  liftEq r (CommutativeT a) (CommutativeT b) = liftEq r a b

-- | @since 99999
instance (Ord1 (t m)) => Ord1 (CommutativeT t m) where
  liftCompare c (CommutativeT a) (CommutativeT b) = liftCompare c a b

-- | Agrees with the `Read` instance.
--
-- >>> import "base" Data.Char (Char)
-- >>> import "base" Data.Functor.Classes (readsPrec1)
-- >>> import "base" Data.Maybe (Maybe (Just))
-- >>> import "base" Data.String (String)
-- >>> import "transformers" Control.Monad.Trans.Identity (IdentityT)
-- >>> let s = "CommutativeT {getCommutativeT = IdentityT (Just 'a')}"
-- >>> readsPrec1 0 s :: [(CommutativeT IdentityT Maybe Char, String)]
-- [(CommutativeT {getCommutativeT = IdentityT (Just 'a')},"")]
--
-- @since 99999
instance (Read1 (t m)) => Read1 (CommutativeT t m) where
  liftReadPrec rp rl =
    let expect l = guard . (l ==) =<< lexP
     in parens . prec 11 $ do
          expect $ Ident "CommutativeT"
          expect $ Punc "{"
          expect $ Ident "getCommutativeT"
          expect $ Punc "="
          a <- reset $ liftReadPrec rp rl
          expect $ Punc "}"
          pure $ CommutativeT a
  liftReadListPrec = liftReadListPrecDefault

-- | Agrees with the `Show` instance.
--
-- >>> import "base" Control.Applicative (pure)
-- >>> import "base" Data.Char (Char)
-- >>> import "base" Data.Functor.Classes (showsPrec1)
-- >>> import "base" Data.Maybe (Maybe)
-- >>> import "transformers" Control.Monad.Trans.Identity (IdentityT)
-- >>> showsPrec1 11 (pure 'a' :: CommutativeT IdentityT Maybe Char) ""
-- "(CommutativeT {getCommutativeT = IdentityT (Just 'a')})"
--
-- @since 99999
instance (Show1 (t m)) => Show1 (CommutativeT t m) where
  liftShowsPrec sp sl d (CommutativeT a) =
    showParen (d >= 11) $
      showString "CommutativeT {getCommutativeT = "
        . liftShowsPrec sp sl 0 a
        . showChar '}'

-- | @since 99999
instance Newtype (CommutativeT t m a) (t m a)

-- | @since 99999
instance (DistributiveT t) => DistributiveT (CommutativeT t) where
  tdistribute = CommutativeT . tdistribute . fmap getCommutativeT

-- | @since 99999
instance (MonadT t) => MonadT (CommutativeT t) where
  tlift = CommutativeT . tlift
  tembed f = over CommutativeT $ tembed (getCommutativeT . f)

-- | @since 99999
instance (TraversableT t) => TraversableT (CommutativeT t) where
  ttraverse f = fmap CommutativeT . ttraverse f . getCommutativeT

-- | @since 99999
instance
  ( FunctorT t,
    MonadTrans t,
    forall m. (Duoidal m) => Duoidal (t m),
    forall m. (Functor m) => Functor (t m)
  ) =>
  DuoidalTrans (CommutativeT t)
  where
  lift = CommutativeT . tmap getSequential . MonadTrans.lift . Sequential

-- | @since 99999
instance
  ( FunctorT t,
    MonadTrans t,
    forall m. (Duoidal m) => Duoidal (t m),
    forall m. (Duoidal.Normal m) => Duoidal.Normal (t m),
    forall m. (Functor m) => Functor (t m)
  ) =>
  NormalTrans (CommutativeT t)

-- | Moves `Commutative` from the underlying functor out to the whole stack.
--   Since @t@ preserves commutativity, the result is commutative.
--
-- @since 99999
lift :: (FunctorT t) => CommutativeT t (Commutative m) a -> Commutative (t m) a
lift (CommutativeT tcma) = Commutative $ tmap getCommutative tcma

-- | Moves `Commutative` from the whole stack in to the underlying functor.
--
-- @since 99999
lower :: (FunctorT t) => Commutative (t m) a -> CommutativeT t (Commutative m) a
lower (Commutative tma) = CommutativeT $ tmap Commutative tma
