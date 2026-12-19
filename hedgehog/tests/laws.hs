{-# LANGUAGE CPP #-}
{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE TypeApplications #-}
#if !MIN_VERSION_GLASGOW_HASKELL(9, 8, 0, 0)
-- Older GHC reports redundant constraints when a passed function doesn’t use
-- the allowed constraints, as is the cas for Proxy’s laws.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
#endif

-- |
-- Copyright: 2024 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
module Main (main) where

import safe "base" Control.Applicative (liftA2, pure, (<*>))
import safe "base" Control.Category ((.))
import safe "base" Data.Complex (Complex ((:+)))
import safe "base" Data.Either (Either)
import safe "base" Data.Function (($))
import safe "base" Data.Functor (fmap, (<$>))
import safe "base" Data.Functor.Identity (Identity (Identity))
import safe "base" Data.Int (Int64)
import safe "base" Data.Monoid qualified as Monoid
import safe "base" Data.Ord (Down (Down), Ordering)
import safe "base" Data.Proxy (Proxy (Proxy))
import safe "base" Data.Ratio (Ratio, Rational)
import safe "base" Data.Semigroup qualified as Semigroup
import safe "base" Data.String (String)
import safe "base" Data.Tuple (Solo)
import safe "base" Data.Word (Word64)
import safe "base" Foreign.C.Types
  ( CBool,
    CSize,
    CUChar,
    CUInt,
    CUIntMax,
    CUIntPtr,
    CULLong,
    CULong,
    CUShort,
  )
import safe "base" Foreign.Ptr (WordPtr)
import safe "base" GHC.Real (infinity)
import safe "base" Numeric.Natural (Natural)
import safe "base" System.IO (IO)
import safe "duoids" Control.Monad.Commutative (Commutative (Commutative))
import safe "duoids" Data.Monoid.Commutative (Comm (Comm))
import safe "duoids-hedgehog" Test.Duoid qualified as Duoid
import safe "duoids-hedgehog" Test.Duoidal qualified as Duoidal
import safe "duoids-hedgehog" Test.Gen qualified as TestGen
import safe "duoids-hedgehog" Test.Semigroup.Green qualified as Green
import safe "duoids-hedgehog" Test.Semigroup.Higman qualified as Higman
import "hedgehog" Hedgehog qualified
import "hedgehog" Hedgehog.Gen qualified as Gen
import safe "hedgehog" Hedgehog.Main qualified as Hedgehog
import "hedgehog" Hedgehog.Range qualified as Range
import safe "base" Prelude (Integer, fromIntegral, maxBound, minBound, (+), (-))

-- | `Rational`, including the infinities its `Duoid` instances use. Half the
--   values are infinite, because the combinations of infinities are the most
--   interesting cases (and expose a bug in the @base@ instances).
genExtendedRational :: Hedgehog.Gen Rational
genExtendedRational =
  Gen.frequency
    [ ( 2,
        Gen.realFrac_
          -- The range bounds here push it just outside the range of `Bounded`
          -- integers.
          . Range.linearFracFrom 0 (fromIntegral (minBound :: Int64) - 1)
          $ fromIntegral (maxBound :: Word64) + 1
      ),
      (1, pure infinity),
      (1, pure -infinity)
    ]

-- | Never empty, since it can obscure how combinations were reached.
genString :: Hedgehog.Gen String
genString = Gen.string (Range.constant 1 2) $ Gen.element "ab"

-- |
--
--  __NOTE__: This uses `Gen.either_`, because `Gen.either` makes `Left` rare as
--            the size grows.
genEither :: Hedgehog.Gen a -> Hedgehog.Gen (Either String a)
genEither = Gen.either_ genString

genNatural :: Hedgehog.Gen Natural
genNatural = Gen.integral $ Range.linear 0 100

genWriter :: Hedgehog.Gen a -> Hedgehog.Gen (Natural, a)
genWriter = liftA2 (,) genNatural

-- | `Rational`’s units differ, so this writer isn’t normal.
genRationalWriter :: Hedgehog.Gen a -> Hedgehog.Gen (Rational, a)
genRationalWriter =
  liftA2 (,) . Gen.realFrac_ $ Range.linearFracFrom 0 (-100) 100

-- | Only 0 and 1, so that three random outputs of a multi-output writer are
--   often in order, as `Test.Duoidal.validate`’s transitivity check needs.
genBit :: Hedgehog.Gen Natural
genBit = Gen.integral $ Range.constant 0 1

genWriter3 :: Hedgehog.Gen a -> Hedgehog.Gen (Natural, Natural, a)
genWriter3 genA = (,,) <$> genBit <*> genBit <*> genA

genWriter4 :: Hedgehog.Gen a -> Hedgehog.Gen (Natural, Natural, Natural, a)
genWriter4 genA = (,,,) <$> genBit <*> genBit <*> genBit <*> genA

-- | `genBit` for `Rational`, whose units differ, so these writers aren’t
--   normal.
genRationalBit :: Hedgehog.Gen Rational
genRationalBit = Gen.element [0, 1]

genRationalWriter3 :: Hedgehog.Gen a -> Hedgehog.Gen (Rational, Rational, a)
genRationalWriter3 genA =
  (,,) <$> genRationalBit <*> genRationalBit <*> genA

genRationalWriter4 ::
  Hedgehog.Gen a -> Hedgehog.Gen (Rational, Rational, Rational, a)
genRationalWriter4 genA =
  (,,,) <$> genRationalBit <*> genRationalBit <*> genRationalBit <*> genA

-- | Small, so that random values often divide each other.
genSmallNatural :: Hedgehog.Gen Natural
genSmallNatural = Gen.integral $ Range.constant 0 12

-- | Checks the duoid laws for types in base, the duoidal laws for functors in
--   base and this package, and the `Data.Semigroup.Higman.PreOrd` laws for
--   semigroups in base. `IO` and @(->) r@ have no `Data.Eq.Eq`, so
--   their `Duoidal` instances go unchecked.
--
-- @since 0.0.1
main :: IO ()
main =
  Hedgehog.defaultMain $
    fmap
      Hedgehog.checkParallel
      [ Duoid.validateNormal
          . Gen.integral @_ @Natural
          . Range.linearFrom 0 0
          -- The range bound here pushes it just outside the range of
          -- `Bounded` integers.
          $ fromIntegral (maxBound :: Word64) + 1,
        Duoid.validateNormal @(Ratio Natural)
          . Gen.realFrac_
          -- The range bounds here push it just outside the range of
          -- `Bounded` integers.
          . Range.linearFracFrom 0 0
          $ fromIntegral (maxBound :: Word64) + 1,
        Duoid.validate genExtendedRational,
        -- `Rational`’s units differ, so this case shouldn’t allow `Normal`.
        Duoid.validate $
          (,,,)
            <$> genNatural
            <*> genNatural
            <*> genNatural
            <*> genExtendedRational,
        Duoid.validateNormal $ Gen.word Range.linearBounded,
        Duoid.validateNormal $ Gen.word16 Range.linearBounded,
        Duoid.validateNormal $ Gen.word32 Range.linearBounded,
        Duoid.validateNormal $ Gen.word64 Range.linearBounded,
        Duoid.validateNormal $ Gen.word8 Range.linearBounded,
        Duoid.validateNormal @CBool $ Gen.integral Range.linearBounded,
        Duoid.validateNormal @CSize $ Gen.integral Range.linearBounded,
        Duoid.validateNormal @CUChar $ Gen.integral Range.linearBounded,
        Duoid.validateNormal @CUInt $ Gen.integral Range.linearBounded,
        Duoid.validateNormal @CUIntMax $ Gen.integral Range.linearBounded,
        Duoid.validateNormal @CUIntPtr $ Gen.integral Range.linearBounded,
        Duoid.validateNormal @CULLong $ Gen.integral Range.linearBounded,
        Duoid.validateNormal @CULong $ Gen.integral Range.linearBounded,
        Duoid.validateNormal @CUShort $ Gen.integral Range.linearBounded,
        Duoid.validateNormal @WordPtr $ Gen.integral Range.linearBounded,
        Duoid.validateNormal $ pure (),
        Duoid.validateNormal $ Comm . Monoid.Sum <$> genNatural,
        -- Normal components have equal units, so only the non-normal ones show
        -- a tuple using the wrong unit.
        Duoid.validateNormal $ (,) <$> genNatural <*> genNatural,
        Duoid.validate $ (,) <$> genExtendedRational <*> genExtendedRational,
        Duoid.validateNormal $ (,,) <$> genNatural <*> genNatural <*> genNatural,
        Duoid.validate $
          (,,)
            <$> genExtendedRational
            <*> genExtendedRational
            <*> genExtendedRational,
        Duoid.validateNormal $
          (,,,) <$> genNatural <*> genNatural <*> genNatural <*> genNatural,
        Duoid.validate $
          (,,,)
            <$> genExtendedRational
            <*> genExtendedRational
            <*> genExtendedRational
            <*> genExtendedRational,
        -- Sequencing stops at the first error, so interchange can drop some.
        Duoidal.validateNormal genEither,
        Duoidal.validateNormal TestGen.maybe,
        Duoidal.validateNormal $ fmap Identity,
        Duoidal.validateNormal $ fmap Commutative . TestGen.maybe,
        Duoidal.validateCommutative $ fmap Commutative . TestGen.maybe,
        Duoidal.validateCommutative TestGen.maybe,
        Duoidal.validateCommutative $ fmap Identity,
        Duoidal.validateCommutative $ \genA -> (:+) <$> genA <*> genA,
        Duoidal.validateCommutative $ fmap Down,
        Duoidal.validateCommutative $ fmap Monoid.Dual,
        Duoidal.validateCommutative $ fmap Monoid.First . TestGen.maybe,
        Duoidal.validateCommutative $ fmap Monoid.Last . TestGen.maybe,
        Duoidal.validateCommutative $ fmap Monoid.Product,
        Duoidal.validateCommutative $ fmap Monoid.Sum,
        Duoidal.validateCommutative $ fmap Semigroup.First,
        Duoidal.validateCommutative $ fmap Semigroup.Last,
        Duoidal.validateCommutative $ fmap Semigroup.Max,
        Duoidal.validateCommutative $ fmap Semigroup.Min,
        Duoidal.validateCommutative $ \_ -> pure Proxy,
        Duoidal.validateCommutative @Solo $ fmap pure,
        Duoidal.validateNormal $ \genA -> (:+) <$> genA <*> genA,
        Duoidal.validateNormal $ fmap Down,
        Duoidal.validateNormal $ fmap Monoid.Dual,
        Duoidal.validateNormal $ fmap Monoid.First . TestGen.maybe,
        Duoidal.validateNormal $ fmap Monoid.Last . TestGen.maybe,
        Duoidal.validateNormal $ fmap Monoid.Product,
        Duoidal.validateNormal $ fmap Monoid.Sum,
        Duoidal.validateNormal $ fmap Semigroup.First,
        Duoidal.validateNormal $ fmap Semigroup.Last,
        Duoidal.validateNormal $ fmap Semigroup.Max,
        Duoidal.validateNormal $ fmap Semigroup.Min,
        Duoidal.validateNormal $ \_ -> pure Proxy,
        Duoidal.validateNormal @Solo $ fmap pure,
        -- Output combines by `max` in parallel and `+` in sequence, and a
        -- maximum of sums is at most the sum of maxima.
        Duoidal.validateNormal genWriter,
        Duoidal.validate genRationalWriter,
        Duoidal.validateNormal genWriter3,
        Duoidal.validate genRationalWriter3,
        Duoidal.validateNormal genWriter4,
        Duoidal.validateNormal $ fmap Monoid.Ap . genEither,
        Duoidal.validateNormal $ fmap Monoid.Ap . genWriter,
        Duoidal.validate $ fmap Monoid.Ap . genRationalWriter,
        Duoid.validateNormal $ Monoid.Ap <$> TestGen.maybe genBit,
        Duoid.validateNormal $ Monoid.Ap <$> genEither genBit,
        Duoid.validateNormal $ Monoid.Ap <$> genWriter genBit,
        Duoid.validate $ Monoid.Ap <$> genEither genExtendedRational,
        Duoid.validate $ Monoid.Ap <$> genRationalWriter genExtendedRational,
        Duoidal.validate genRationalWriter4,
        Higman.validate genString,
        Higman.validate . Gen.nonEmpty (Range.constant 1 2) $ Gen.element "ab",
        Higman.validate $ pure (),
        Higman.validate $ Monoid.Sum <$> genSmallNatural,
        Higman.validate $ Semigroup.Max <$> genSmallNatural,
        Higman.validate $ Semigroup.Min <$> genSmallNatural,
        Higman.validate $ Monoid.Product <$> genSmallNatural,
        Higman.validate $
          Monoid.Product <$> Gen.integral @_ @Integer (Range.constant (-12) 12),
        Higman.validate $
          Monoid.Sum <$> Gen.integral @_ @Integer (Range.constant (-12) 12),
        Higman.validate $ Monoid.Any <$> Gen.bool,
        Higman.validate $ Monoid.All <$> Gen.bool,
        Higman.validate $ Gen.enumBounded @_ @Ordering,
        Higman.validate $ TestGen.maybe genString,
        Higman.validate $ Semigroup.First <$> genSmallNatural,
        Higman.validate $ Semigroup.Last <$> genSmallNatural,
        Higman.validate $ Monoid.First <$> TestGen.maybe genSmallNatural,
        Higman.validate $ Monoid.Last <$> TestGen.maybe genSmallNatural,
        Higman.validate $ Monoid.Dual <$> genString,
        Higman.validate $ Down <$> genString,
        Higman.validate $ Identity <$> genString,
        Higman.validate $ pure (Proxy :: Proxy Natural),
        Higman.validate $ (,) <$> genString <*> (Monoid.Sum <$> genSmallNatural),
        Higman.validate $
          (,,)
            <$> genString
            <*> (Monoid.Sum <$> genSmallNatural)
            <*> (Monoid.Any <$> Gen.bool),
        Higman.validate $
          (,,,)
            <$> genString
            <*> (Monoid.Sum <$> genSmallNatural)
            <*> (Monoid.Any <$> Gen.bool)
            <*> (Semigroup.Max <$> genSmallNatural),
        Green.validate genString,
        Green.validate . Gen.nonEmpty (Range.constant 1 2) $ Gen.element "ab",
        Green.validate $ pure (),
        Green.validate $ Monoid.Sum <$> genSmallNatural,
        Green.validate $ Semigroup.Max <$> genSmallNatural,
        Green.validate $ Semigroup.Min <$> genSmallNatural,
        Green.validate $ Monoid.Product <$> genSmallNatural,
        Green.validate $
          Monoid.Product <$> Gen.integral @_ @Integer (Range.constant (-12) 12),
        Green.validate $
          Monoid.Sum <$> Gen.integral @_ @Integer (Range.constant (-12) 12),
        Green.validate $ Monoid.Any <$> Gen.bool,
        Green.validate $ Monoid.All <$> Gen.bool,
        Green.validate $ Gen.enumBounded @_ @Ordering,
        Green.validate $ Gen.maybe genString,
        Green.validate $ Semigroup.First <$> genSmallNatural,
        Green.validate $ Semigroup.Last <$> genSmallNatural,
        Green.validate $ Monoid.First <$> Gen.maybe genSmallNatural,
        Green.validate $ Monoid.Last <$> Gen.maybe genSmallNatural,
        Green.validate $ Monoid.Dual <$> genString,
        Green.validate $ Down <$> genString,
        Green.validate $ Identity <$> genString,
        Green.validate $ pure (Proxy :: Proxy Natural),
        Green.validate $ (,) <$> genString <*> (Monoid.Sum <$> genSmallNatural),
        Green.validate $
          (,,)
            <$> genString
            <*> (Monoid.Sum <$> genSmallNatural)
            <*> (Monoid.Any <$> Gen.bool),
        Green.validate $
          (,,,)
            <$> genString
            <*> (Monoid.Sum <$> genSmallNatural)
            <*> (Monoid.Any <$> Gen.bool)
            <*> (Semigroup.Max <$> genSmallNatural)
      ]
