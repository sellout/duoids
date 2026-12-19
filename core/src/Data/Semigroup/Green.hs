{-# LANGUAGE Safe #-}

-- |
-- Copyright: 2026 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- [Green’s relations](https://en.wikipedia.org/wiki/Green%27s_relations)
-- compare elements of a semigroup by the principal ideals they generate (that
-- is, how they factor: @x `hasFactor` y@ is @x ≤ y@), so a product is below its
-- factors, and an identity is the top. Each is a preorder, and the elements
-- that are factors of each other form the equivalence classes named ℒ, ℛ and 𝒥.
--
-- Each relation asks whether some cofactors exist, so it’s decidable only for
-- some semigroups. The classes here are for the decidable cases. The module is
-- meant to be imported qualified:
--
-- > import Data.Semigroup.Green qualified as Green
--
-- __TODO__: Only the 𝒥-preorder is here so far. Others should follow the same
--           scheme, naming each class for the principal ideals it compares and
--           each method for the side of the factor (ℒ compares left ideals,
--           which give right factors):
--
--         - ≤ℒ: @LeftIdealOrd@, @hasRightFactor@ (flipped @isSuffixOf@ on
--           lists);
--         - ≤ℛ: @RightIdealOrd@, @hasLeftFactor@ (flipped @isPrefixOf@ on
--           lists);
--
--           both with `IdealOrd` as superclass. The equivalences would be
--           functions: @sameIdeal@ (𝒥), @sameLeftIdeal@ (ℒ), @sameRightIdeal@
--           (ℛ) and @sameLeftAndRightIdeal@ (ℋ). 𝒟 needs a witness, so it would
--           be a method, perhaps @connected@, but it equals 𝒥 in finite
--           semigroups, so we haven’t needed it yet.
--
-- @since 99999
module Data.Semigroup.Green
  ( IdealOrd,
    hasFactor,
  )
where

import "base" Data.Bool (Bool (False, True), (&&), (||))
import "base" Data.Eq (Eq, (/=), (==))
import "base" Data.Foldable (toList)
import "base" Data.Function (const, flip)
import "base" Data.Functor.Identity (Identity (Identity))
import "base" Data.Kind (Constraint, Type)
import "base" Data.List (isInfixOf)
import "base" Data.List.NonEmpty (NonEmpty)
import "base" Data.Maybe (Maybe, isNothing, maybe)
import "base" Data.Monoid (Dual)
import "base" Data.Monoid qualified as Monoid
import "base" Data.Ord (Down (Down), Ord, Ordering (EQ), (<=), (>=))
import "base" Data.Proxy (Proxy (Proxy))
import "base" Data.Semigroup (Semigroup)
import "base" Data.Semigroup qualified as Semigroup
import "base" Numeric.Natural (Natural)
import "base" Prelude (Integer, rem)

-- $setup
-- >>> import "base" Data.Int (Int)
-- >>> import "base" Data.Maybe (Maybe (Just, Nothing))
-- >>> import "base" Data.Monoid qualified as Monoid
-- >>> import "base" Data.Ord (Ordering (EQ, GT, LT))
-- >>> import "base" Data.Semigroup (Max (Max))
-- >>> import "base" Numeric.Natural (Natural)
-- >>> import "base" Prelude (Integer)

-- | Green’s 𝒥-preorder on a semigroup: @x `hasFactor` y@ when
--   @x = u \<\> y \<\> v@, where either of @u@ and @v@ may be absent.
--
--   `hasFactor` should be a preorder, with @(x \<\> y) `hasFactor` x@ and
--   @(x \<\> y) `hasFactor` y@.
--
-- >>> "abc" `hasFactor` "b"
-- True
-- >>> "abc" `hasFactor` "ac"
-- False
-- >>> Max (5 :: Int) `hasFactor` Max 3
-- True
--
-- @since 99999
type IdealOrd :: Type -> Constraint
class (Semigroup e) => IdealOrd e where
  -- | Whether the second value is a factor of the first.
  --
  -- @since 99999
  hasFactor :: e -> e -> Bool

-- | @since 99999
instance (Eq a) => IdealOrd [a] where
  hasFactor = flip isInfixOf

-- | @since 99999
instance (Eq a) => IdealOrd (NonEmpty a) where
  hasFactor x y = toList y `isInfixOf` toList x

-- | @since 99999
instance IdealOrd () where
  hasFactor () () = True

-- | @since 99999
instance IdealOrd (Monoid.Sum Natural) where
  hasFactor (Monoid.Sum x) (Monoid.Sum y) = y <= x

-- | @since 99999
instance (Ord a) => IdealOrd (Semigroup.Max a) where
  hasFactor (Semigroup.Max x) (Semigroup.Max y) = y <= x

-- | @since 99999
instance (Ord a) => IdealOrd (Semigroup.Min a) where
  hasFactor (Semigroup.Min x) (Semigroup.Min y) = y >= x

-- | Every number divides 0, so it’s the bottom.
--
-- >>> Monoid.Product (12 :: Natural) `hasFactor` Monoid.Product 3
-- True
-- >>> Monoid.Product (12 :: Natural) `hasFactor` Monoid.Product 5
-- False
-- >>> Monoid.Product (0 :: Natural) `hasFactor` Monoid.Product 5
-- True
--
-- @since 99999
instance IdealOrd (Monoid.Product Natural) where
  hasFactor (Monoid.Product x) (Monoid.Product y) =
    x == 0 || y /= 0 && x `rem` y == 0

-- | As for @`Monoid.Product` `Natural`@, but signs don’t matter, since @-1@ is
--   a unit.
--
-- >>> Monoid.Product (12 :: Integer) `hasFactor` Monoid.Product (-3)
-- True
--
-- @since 99999
instance IdealOrd (Monoid.Product Integer) where
  hasFactor (Monoid.Product x) (Monoid.Product y) =
    x == 0 || y /= 0 && x `rem` y == 0

-- | Everything, since @x = (x - y) + y@.
--
-- @since 99999
instance IdealOrd (Monoid.Sum Integer) where
  hasFactor _ _ = True

-- | `True` absorbs, so everything is a factor of it.
--
-- >>> Monoid.Any False `hasFactor` Monoid.Any True
-- False
--
-- @since 99999
instance IdealOrd Monoid.Any where
  hasFactor (Monoid.Any x) (Monoid.Any y) = y <= x

-- | `False` absorbs, so everything is a factor of it.
--
-- >>> Monoid.All True `hasFactor` Monoid.All False
-- False
--
-- @since 99999
instance IdealOrd Monoid.All where
  hasFactor (Monoid.All x) (Monoid.All y) = x <= y

-- | `Data.Ord.LT` and `Data.Ord.GT` absorb, so everything is a factor of
--   them, and only `EQ` is a factor of `EQ`.
--
-- >>> LT `hasFactor` GT
-- True
-- >>> EQ `hasFactor` GT
-- False
--
-- @since 99999
instance IdealOrd Ordering where
  hasFactor x y = x /= EQ || y == EQ

-- | `Data.Maybe.Nothing` is the unit, so it’s a factor of everything, and
--   `Data.Maybe.Just` factors as its contents do.
--
-- >>> Just "abc" `hasFactor` Just "b"
-- True
-- >>> Nothing `hasFactor` Just "b"
-- False
--
-- @since 99999
instance (IdealOrd e) => IdealOrd (Maybe e) where
  hasFactor x = maybe True (\y' -> maybe False (`hasFactor` y') x)

-- | Everything, since @x = x \<\> y@.
--
-- @since 99999
instance IdealOrd (Semigroup.First a) where
  hasFactor _ _ = True

-- | Everything, since @x = y \<\> x@.
--
-- @since 99999
instance IdealOrd (Semigroup.Last a) where
  hasFactor _ _ = True

-- | A `Data.Maybe.Just` absorbs, so everything is a factor of it, and
--   @`Monoid.First` `Data.Maybe.Nothing`@ has no factor but itself.
--
-- >>> Monoid.First Nothing `hasFactor` Monoid.First (Just 'a')
-- False
--
-- @since 99999
instance IdealOrd (Monoid.First a) where
  hasFactor (Monoid.First x) (Monoid.First y) =
    maybe (isNothing y) (const True) x

-- | A `Data.Maybe.Just` absorbs, so everything is a factor of it, and
--   @`Monoid.Last` `Data.Maybe.Nothing`@ has no factor but itself.
--
-- @since 99999
instance IdealOrd (Monoid.Last a) where
  hasFactor (Monoid.Last x) (Monoid.Last y) =
    maybe (isNothing y) (const True) x

-- | The underlying order, since reversing the operation reverses each
--   factorization.
--
-- @since 99999
instance (IdealOrd e) => IdealOrd (Dual e) where
  hasFactor (Monoid.Dual x) (Monoid.Dual y) = hasFactor x y

-- | @since 99999
instance (IdealOrd e) => IdealOrd (Down e) where
  hasFactor (Down x) (Down y) = hasFactor x y

-- | @since 99999
instance (IdealOrd e) => IdealOrd (Identity e) where
  hasFactor (Identity x) (Identity y) = hasFactor x y

-- | @since 99999
instance IdealOrd (Proxy e) where
  hasFactor Proxy Proxy = True

-- | The product order. It satisfies the laws for any semigroups, but it’s
--   exactly Green’s 𝒥-preorder only for monoids: otherwise, a factor’s
--   cofactors must be absent in every component or in none.
--
-- >>> ("abc", Monoid.Sum (3 :: Natural)) `hasFactor` ("b", Monoid.Sum 2)
-- True
--
-- @since 99999
instance (IdealOrd a, IdealOrd b) => IdealOrd (a, b) where
  hasFactor (x, x') (y, y') = hasFactor x y && hasFactor x' y'

-- | The product order, as for pairs.
--
-- @since 99999
instance (IdealOrd a, IdealOrd b, IdealOrd c) => IdealOrd (a, b, c) where
  hasFactor (x, x', x'') (y, y', y'') =
    hasFactor x y && hasFactor x' y' && hasFactor x'' y''

-- | The product order, as for pairs.
--
-- @since 99999
instance
  (IdealOrd a, IdealOrd b, IdealOrd c, IdealOrd d) =>
  IdealOrd (a, b, c, d)
  where
  hasFactor (x, x', x'', x''') (y, y', y'', y''') =
    hasFactor x y
      && hasFactor x' y'
      && hasFactor x'' y''
      && hasFactor x''' y'''
