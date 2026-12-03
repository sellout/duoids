{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE UndecidableInstances #-}
-- NOTE: The orphan instances can’t move to their own module without a bunch of
--       duplication.
{-# OPTIONS_GHC -Wno-orphans #-}

-- |
-- Copyright: 2024 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
module Control.Duoidal.Trans.Class
  ( DuoidalTrans (lift),
    NormalTrans,
  )
where

import "base" Control.Applicative (Applicative)
import "base" Control.Applicative qualified as Base (liftA2, pure, (<*>))
import "base" Control.Category (id, (.))
import "base" Control.Monad (Monad)
import "base" Control.Monad qualified as Base (ap, (>>=))
import "base" Control.Monad.Fail (MonadFail)
import "base" Control.Monad.Fail qualified as Base (fail)
import "base" Control.Monad.Fix (MonadFix)
import "base" Control.Monad.Fix qualified as Base (mfix)
import "base" Data.Bool (not, (&&), (||))
import "base" Data.Either (Either (Left), either, isLeft)
import "base" Data.Foldable (Foldable, all, null)
import "base" Data.Function (const, ($))
import "base" Data.Functor (fmap)
import "base" Data.Functor.Compose (Compose (Compose), getCompose)
import "base" Data.Kind (Constraint, Type)
import "base" Data.Semigroup (Semigroup)
import "duoids" Control.Duoidal
  ( Duoidal,
    DuoidalIO,
    LaxOrd1,
    Parallel (Parallel),
    Sequential (Sequential),
    getParallel,
    getSequential,
    liftA2,
    liftIO,
    liftLaxLE,
    pure,
    return,
    (=<<),
  )
import "duoids" Control.Duoidal qualified as Duoidal
import "duoids" Data.Duoid (Duoid, LaxOrd, laxLE, sempty, (>->), (|-|))
import "duoids" Data.Duoid qualified as Duoid (Normal)
import "transformers" Control.Monad.Trans.Except (ExceptT (ExceptT), runExceptT)
import "transformers" Control.Monad.Trans.Writer (WriterT (WriterT), runWriterT)
import "base" Prelude (error)

-- $setup
-- >>> import "base" Data.Either (Either (Left, Right))
-- >>> import "base" Data.Eq ((==))
-- >>> import "base" Data.String (String)
-- >>> import "base" Numeric.Natural (Natural)
-- >>> import "duoids" Control.Duoidal (liftLaxLE)
-- >>> import "transformers" Control.Monad.Trans.Except (ExceptT (ExceptT))
-- >>> import "transformers" Control.Monad.Trans.Except (throwE)

-- | Transformers that preserve `Duoidal`.
--
-- @since 0.0.1
type DuoidalTrans :: ((Type -> Type) -> Type -> Type) -> Constraint
class (forall m. (Duoidal m) => Duoidal (t m)) => DuoidalTrans t where
  -- | Embeds an action of the underlying functor.
  --
  -- @since 0.0.1
  lift :: (Duoidal m) => m a -> t m a

-- | Transformers that preserve `Duoidal.Normal`.
--
-- @since 0.0.1
type NormalTrans :: ((Type -> Type) -> Type -> Type) -> Constraint
class (DuoidalTrans t, forall m. (Duoidal.Normal m) => Duoidal.Normal (t m)) => NormalTrans t

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Semigroup e, Duoidal m) => Applicative (Parallel (ExceptT e m)) where
  pure = Parallel . lift . pure
  liftA2 f (Parallel (ExceptT a)) (Parallel (ExceptT b)) =
    Parallel
      . ExceptT
      . fmap getParallel
      . getParallel
      . getCompose
      . Base.liftA2 f (Compose . Parallel $ fmap Parallel a)
      . Compose
      . Parallel
      $ fmap Parallel b

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance
  (Semigroup e, Duoidal m) =>
  Applicative (Sequential (ExceptT e m))
  where
  pure = Sequential . ExceptT . return . return
  (<*>) = Base.ap

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Semigroup e, Duoidal m) => Monad (Sequential (ExceptT e m)) where
  (Sequential (ExceptT m)) >>= k =
    Sequential . ExceptT $
      either (return . Left) (runExceptT . getSequential . k) =<< m

-- | @since 99999
instance
  (Semigroup e, MonadFail (Sequential m), Duoidal m) =>
  MonadFail (Sequential (ExceptT e m))
  where
  fail = Sequential . ExceptT . Duoidal.fail

-- | As with transformers’ @`MonadFix` (`ExceptT` e m)@, using the result of
--   an action that throws is an error.
--
-- @since 99999
instance
  (Semigroup e, MonadFix (Sequential m), Duoidal m) =>
  MonadFix (Sequential (ExceptT e m))
  where
  mfix f =
    Sequential . ExceptT . Duoidal.mfix $
      runExceptT
        . getSequential
        . f
        . either
          ( const $
              error
                "mfix (ExceptT): inner computation returned Left value"
          )
          id

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Semigroup e, DuoidalIO m) => DuoidalIO (ExceptT e m) where
  liftIO = lift . liftIO

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Semigroup e) => DuoidalTrans (ExceptT e) where
  lift = ExceptT . fmap pure

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Semigroup e, Duoidal.Normal m) => Duoidal.Normal (ExceptT e m)

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Semigroup e) => NormalTrans (ExceptT e)

-- | The underlying functor’s order, with `Either`’s order on its results, plus
--   one more case: @`liftLaxLE` r x y@ is also `Data.Bool.True` when every
--   result in @y@ is a failure and every result in @x@ is below every result in
--   @y@ (which implies that every result in @x@ is also a failure).
--
-- >>> let failure = ExceptT (Left "m") :: ExceptT String (Either String) ()
-- >>> let thrown = throwE "e" :: ExceptT String (Either String) ()
-- >>> liftLaxLE (==) failure thrown
-- True
-- >>> liftLaxLE (==) thrown failure
-- False
-- >>> let more = ExceptT (1, Left "ab") :: ExceptT String ((,) Natural) ()
-- >>> let less = ExceptT (0, Left "b") :: ExceptT String ((,) Natural) ()
-- >>> liftLaxLE (==) more less
-- True
-- >>> liftLaxLE (==) less more
-- False
--
-- @since 99999
instance
  (Semigroup e, Foldable m, LaxOrd1 (Either e), LaxOrd1 m) =>
  LaxOrd1 (ExceptT e m)
  where
  liftLaxLE r (ExceptT x) (ExceptT y) =
    liftLaxLE (liftLaxLE r) x y
      || not (null y) && all isLeft y && all (\a -> all (liftLaxLE r a) y) x

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Duoid w, Duoidal m) => Applicative (Parallel (WriterT w m)) where
  pure = Parallel . lift . pure
  Parallel (WriterT f) <*> Parallel (WriterT v) =
    Parallel . WriterT $ liftA2 k f v
    where
      k ~(a, w) ~(b, w') = (a b, w |-| w')

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Duoid w, Duoidal m) => Applicative (Sequential (WriterT w m)) where
  pure = Sequential . lift . return
  (<*>) = Base.ap

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Duoid w, Duoidal m) => Monad (Sequential (WriterT w m)) where
  (Sequential (WriterT m)) >>= k = Sequential . WriterT $ Duoidal.do
    ~(a, w) <- m
    ~(b, w') <- runWriterT . getSequential $ k a
    return (b, w >-> w')

-- | @since 99999
instance
  (Duoid w, MonadFail (Sequential m), Duoidal m) =>
  MonadFail (Sequential (WriterT w m))
  where
  fail = Sequential . WriterT . Duoidal.fail

-- | @since 99999
instance
  (Duoid w, MonadFix (Sequential m), Duoidal m) =>
  MonadFix (Sequential (WriterT w m))
  where
  mfix f =
    Sequential . WriterT . Duoidal.mfix $
      \ ~(a, _) -> runWriterT . getSequential $ f a

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Duoid w, DuoidalIO m) => DuoidalIO (WriterT w m) where
  liftIO = lift . liftIO

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Duoid w) => DuoidalTrans (WriterT w) where
  lift m = WriterT $ fmap (,sempty) m

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Duoidal.Normal m, Duoid.Normal w) => Duoidal.Normal (WriterT w m)

-- | The underlying functor’s order, with the writee’s order on the output.
--
-- @since 99999
instance (LaxOrd w, LaxOrd1 m) => LaxOrd1 (WriterT w m) where
  liftLaxLE r (WriterT a) (WriterT b) =
    liftLaxLE (\(x, w) (y, w') -> r x y && laxLE w w') a b

-- |
--
-- - moved from @Control.Duoidal.Trans.Orphans@ in 99999
--
-- @since 0.0.1
instance (Duoid.Normal w) => NormalTrans (WriterT w)
