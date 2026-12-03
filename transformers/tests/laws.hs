{-# LANGUAGE Trustworthy #-}
-- Comparing and showing `ReaderT` needs instances for it.
{-# OPTIONS_GHC -Wno-orphans #-}

-- |
-- Copyright: 2026 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
module Main
  ( main,
  )
where

import safe "base" Control.Applicative ((<*>))
import safe "base" Control.Category ((.))
import safe "base" Data.Bool (Bool (False, True), bool, (&&))
import safe "base" Data.Either (Either)
import safe "base" Data.Eq (Eq, (==))
import safe "base" Data.Function (($))
import safe "base" Data.Functor (fmap, (<$>))
import safe "base" Data.Ord ((>))
import safe "base" Data.Ratio (Rational)
import safe "base" Data.String (String)
import safe "base" Numeric.Natural (Natural)
import safe "base" System.IO (IO)
import safe "base" Text.Show (Show, showParen, showString, showsPrec)
import safe "duoidal-transformers" Control.Duoidal.Trans.Class (lift)
import safe "duoids" Control.Duoidal (Duoidal, LaxOrd1, liftLaxLE)
import safe "duoids-hedgehog" Test.Duoidal qualified as Duoidal
import safe "duoids-hedgehog" Test.Gen qualified as TestGen
import "hedgehog" Hedgehog qualified
import "hedgehog" Hedgehog.Gen qualified as Gen
import safe "hedgehog" Hedgehog.Main qualified as Hedgehog
import "hedgehog" Hedgehog.Range qualified as Range
import safe "transformers" Control.Monad.Trans.Except (ExceptT (ExceptT))
import safe "transformers" Control.Monad.Trans.Identity (IdentityT (IdentityT))
import safe "transformers" Control.Monad.Trans.Maybe (MaybeT (MaybeT))
import safe "transformers" Control.Monad.Trans.Reader (ReaderT (ReaderT))
import safe "transformers" Control.Monad.Trans.Writer (WriterT (WriterT))

-- | Never empty, since an empty error can hide that two were combined.
genString :: Hedgehog.Gen String
genString = Gen.string (Range.constant 1 2) $ Gen.element "ab"

-- | `Either` accumulates errors in parallel and stops at the first in
--   sequence, so an underlying action run the wrong way is visible. This uses
--   `Gen.either_`, because `Gen.either` makes `Left` rare as the size grows.
genEither :: Hedgehog.Gen a -> Hedgehog.Gen (Either String a)
genEither = Gen.either_ genString

genExceptT :: Hedgehog.Gen a -> Hedgehog.Gen (ExceptT String (Either String) a)
genExceptT = fmap ExceptT . genEither . genEither

-- | The output is only 0 or 1, so that three random outputs are often in
--   order, as `Duoidal.validateNormal`’s transitivity check needs.
genWriterT :: Hedgehog.Gen a -> Hedgehog.Gen (WriterT Natural (Either String) a)
genWriterT genA =
  fmap WriterT . genEither $
    (,) <$> genA <*> Gen.integral (Range.constant 0 1)

genExceptTOverWriter ::
  Hedgehog.Gen a -> Hedgehog.Gen (ExceptT String ((,) Natural) a)
genExceptTOverWriter genA =
  fmap ExceptT $ (,) <$> Gen.integral (Range.constant 0 1) <*> genEither genA

-- | Only 0 or 1, like `genWriterT`’s output. `Rational`’s units differ, so a
--   writer of it isn’t normal.
genRationalBit :: Hedgehog.Gen Rational
genRationalBit = Gen.element [0, 1]

genRationalWriterT ::
  Hedgehog.Gen a -> Hedgehog.Gen (WriterT Rational (Either String) a)
genRationalWriterT genA =
  fmap WriterT . genEither $ (,) <$> genA <*> genRationalBit

-- | A non-normal underlying functor.
genRationalWriter :: Hedgehog.Gen a -> Hedgehog.Gen (Rational, a)
genRationalWriter genA = (,) <$> genRationalBit <*> genA

genWriterTOverWriter ::
  Hedgehog.Gen a -> Hedgehog.Gen (WriterT Natural ((,) Rational) a)
genWriterTOverWriter genA =
  fmap WriterT . genRationalWriter $
    (,) <$> genA <*> Gen.integral (Range.constant 0 1)

genExceptTOverRationalWriter ::
  Hedgehog.Gen a -> Hedgehog.Gen (ExceptT String ((,) Rational) a)
genExceptTOverRationalWriter = fmap ExceptT . genRationalWriter . genEither

genIdentityT :: Hedgehog.Gen a -> Hedgehog.Gen (IdentityT (Either String) a)
genIdentityT = fmap IdentityT . genEither

genMaybeT :: Hedgehog.Gen a -> Hedgehog.Gen (MaybeT (Either String) a)
genMaybeT = fmap MaybeT . genEither . TestGen.maybe

-- | Over a writer, whose output a `Nothing` can skip.
genMaybeTOverWriter :: Hedgehog.Gen a -> Hedgehog.Gen (MaybeT ((,) Natural) a)
genMaybeTOverWriter genA =
  fmap MaybeT $
    (,) <$> Gen.integral (Range.constant 0 1) <*> TestGen.maybe genA

-- | Compares the results at both environments.
instance (Eq (m a)) => Eq (ReaderT Bool m a) where
  ReaderT f == ReaderT g = f False == g False && f True == g True

-- | Shows the results at both environments, as an argument to `bool`.
instance (Show (m a)) => Show (ReaderT Bool m a) where
  showsPrec d (ReaderT f) =
    showParen (d > 10) $
      showString "ReaderT (bool "
        . showsPrec 11 (f False)
        . showString " "
        . showsPrec 11 (f True)
        . showString ")"

-- | The underlying order at both environments.
laxLEReaderT ::
  (LaxOrd1 m, Eq a) =>
  ReaderT Bool m a ->
  ReaderT Bool m a ->
  Bool
laxLEReaderT (ReaderT f) (ReaderT g) =
  liftLaxLE (==) (f False) (g False) && liftLaxLE (==) (f True) (g True)

-- | An action that can differ in each environment.
genReaderT ::
  (Hedgehog.Gen a -> Hedgehog.Gen (m a)) ->
  Hedgehog.Gen a ->
  Hedgehog.Gen (ReaderT Bool m a)
genReaderT genM genA =
  (\x y -> ReaderT $ bool x y) <$> genM genA <*> genM genA

-- | `lift`, specialized to `ExceptT`.
liftExceptT :: (Duoidal f) => f a -> ExceptT String f a
liftExceptT = lift

-- | `lift`, specialized to `IdentityT`.
liftIdentityT :: (Duoidal f) => f a -> IdentityT f a
liftIdentityT = lift

-- | `lift`, specialized to `MaybeT`.
liftMaybeT :: (Duoidal f) => f a -> MaybeT f a
liftMaybeT = lift

-- | `lift`, specialized to `ReaderT`.
liftReaderT :: (Duoidal f) => f a -> ReaderT Bool f a
liftReaderT = lift

-- | `lift`, specialized to `WriterT`.
liftWriterT :: (Duoidal f) => f a -> WriterT Natural f a
liftWriterT = lift

-- | Checks the laws for transformers’ instances.
--
-- @since 99999
main :: IO ()
main =
  Hedgehog.defaultMain $
    fmap
      Hedgehog.checkParallel
      [ Duoidal.validateNormal genExceptT,
        Duoidal.validateNormal genWriterT,
        Duoidal.validateNormal genExceptTOverWriter,
        Duoidal.validate genRationalWriterT,
        Duoidal.validate genWriterTOverWriter,
        Duoidal.validate genExceptTOverRationalWriter,
        Duoidal.validateNormal genIdentityT,
        Duoidal.validate $ fmap IdentityT . genRationalWriter,
        Duoidal.validateNormal genMaybeT,
        Duoidal.validateNormal genMaybeTOverWriter,
        Duoidal.validate $ fmap MaybeT . genRationalWriter . TestGen.maybe,
        Duoidal.validateNormalWith laxLEReaderT $ genReaderT genEither,
        Duoidal.validateWith laxLEReaderT $ genReaderT genRationalWriter,
        Duoidal.validateEmbedding liftExceptT genEither,
        Duoidal.validateEmbedding liftWriterT genEither,
        Duoidal.validateEmbedding liftIdentityT genEither,
        Duoidal.validateEmbedding liftMaybeT genEither,
        Duoidal.validateHomomorphism liftExceptT genEither,
        Duoidal.validateHomomorphism liftWriterT genEither,
        Duoidal.validateHomomorphism liftIdentityT genEither,
        Duoidal.validateHomomorphism liftMaybeT genEither,
        Duoidal.validateHomomorphism liftReaderT genEither,
        Duoidal.validateHomomorphism liftExceptT genRationalWriter,
        Duoidal.validateHomomorphism liftWriterT genRationalWriter,
        Duoidal.validateHomomorphism liftIdentityT genRationalWriter,
        Duoidal.validateHomomorphism liftMaybeT genRationalWriter,
        Duoidal.validateHomomorphism liftReaderT genRationalWriter
      ]
