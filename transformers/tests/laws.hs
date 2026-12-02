{-# LANGUAGE Trustworthy #-}

-- |
-- Copyright: 2026 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
module Main
  ( main,
  )
where

import safe "base" Control.Applicative ((<*>))
import safe "base" Control.Category ((.))
import safe "base" Data.Either (Either)
import safe "base" Data.Function (($))
import safe "base" Data.Functor (fmap, (<$>))
import safe "base" Data.Ratio (Rational)
import safe "base" Data.String (String)
import safe "base" Numeric.Natural (Natural)
import safe "base" System.IO (IO)
import safe "duoidal-transformers" Control.Duoidal.Trans.Class (lift)
import safe "duoidal-transformers" Control.Duoidal.Trans.Orphans ()
import safe "duoids" Control.Duoidal (Duoidal)
import safe "duoids-hedgehog" Test.Duoidal qualified as Duoidal
import "hedgehog" Hedgehog qualified
import "hedgehog" Hedgehog.Gen qualified as Gen
import safe "hedgehog" Hedgehog.Main qualified as Hedgehog
import "hedgehog" Hedgehog.Range qualified as Range
import safe "transformers" Control.Monad.Trans.Except (ExceptT (ExceptT))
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

-- | `lift`, specialized to `ExceptT`.
liftExceptT :: (Duoidal f) => f a -> ExceptT String f a
liftExceptT = lift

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
        Duoidal.validateNormal genExceptTOverRationalWriter,
        Duoidal.validateEmbedding liftExceptT genEither,
        Duoidal.validateEmbedding liftWriterT genEither
      ]
