{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- |
-- Copyright: 2024 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
module Control.Duoidal.Trans.Orphans () where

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
import "this" Control.Duoidal.Trans.Class (DuoidalTrans, lift)
import "this" Control.Duoidal.Trans.Class qualified as Duoidal (NormalTrans)
import "base" Prelude (errorWithoutStackTrace)

-- $setup
-- >>> import "base" Data.Either (Either (Left, Right))
-- >>> import "base" Data.Eq ((==))
-- >>> import "base" Data.String (String)
-- >>> import "duoids" Control.Duoidal (liftLaxLE)
-- >>> import "transformers" Control.Monad.Trans.Except (ExceptT (ExceptT))

-- |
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
-- @since 0.0.1
instance (Semigroup e, Duoidal m) => Applicative (Sequential (ExceptT e m)) where
  pure = Sequential . ExceptT . return . return
  (<*>) = Base.ap

-- |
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
              errorWithoutStackTrace
                "mfix (ExceptT): inner computation returned Left value"
          )
          id

-- |
--
-- @since 0.0.1
instance (Semigroup e, DuoidalIO m) => DuoidalIO (ExceptT e m) where
  liftIO = lift . liftIO

-- |
--
-- @since 0.0.1
instance (Semigroup e) => DuoidalTrans (ExceptT e) where
  lift = ExceptT . fmap pure

-- |
--
-- @since 0.0.1
instance (Semigroup e, Duoidal m) => Duoidal.Normal (ExceptT e m)

-- |
--
-- @since 0.0.1
instance (Semigroup e) => Duoidal.NormalTrans (ExceptT e)

-- | The underlying functor’s order, with `Either`’s order on its results,
--   plus one more case: a failure of the underlying functor (an action with no
--   results) is below a thrown exception (one whose results are all
--   exceptions).
--
--   Interchange needs that case. Sequencing stops at an exception, so one side
--   of interchange can skip an underlying failure that the other side runs in
--   parallel. A failure isn’t below a success, though, since that would break
--   the monotonicity of `Control.Duoidal.join`.
--
-- >>> let failure = ExceptT (Left "m") :: ExceptT String (Either String) ()
-- >>> let thrown = ExceptT (Right (Left "e")) :: ExceptT String (Either String) ()
-- >>> liftLaxLE (==) failure thrown
-- True
-- >>> liftLaxLE (==) thrown failure
-- False
--
-- @since 99999
instance
  (Semigroup e, Foldable m, LaxOrd1 (Either e), LaxOrd1 m) =>
  LaxOrd1 (ExceptT e m)
  where
  liftLaxLE r (ExceptT x) (ExceptT y) =
    liftLaxLE (liftLaxLE r) x y || null x && not (null y) && all isLeft y

-- |
--
-- @since 0.0.1
instance (Duoid w, Duoidal m) => Applicative (Parallel (WriterT w m)) where
  pure = Parallel . lift . pure
  Parallel (WriterT f) <*> Parallel (WriterT v) = Parallel . WriterT $ liftA2 k f v
    where
      k ~(a, w) ~(b, w') = (a b, w |-| w')

-- |
--
-- @since 0.0.1
instance (Duoid w, Duoidal m) => Applicative (Sequential (WriterT w m)) where
  pure = Sequential . lift . return
  (<*>) = Base.ap

-- |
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
-- @since 0.0.1
instance (Duoid w, DuoidalIO m) => DuoidalIO (WriterT w m) where
  liftIO = lift . liftIO

-- |
--
-- @since 0.0.1
instance (Duoid w) => DuoidalTrans (WriterT w) where
  lift m = WriterT $ fmap (,sempty) m

-- |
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
-- @since 0.0.1
instance (Duoid.Normal w) => Duoidal.NormalTrans (WriterT w)
