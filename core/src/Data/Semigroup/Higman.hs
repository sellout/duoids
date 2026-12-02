{-# LANGUAGE Safe #-}

-- |
-- Copyright: 2026 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- Higman’s divisibility order, from Higman’s [“Ordering by divisibility in
-- abstract algebras”](https://doi.org/10.1112/plms/s3-2.1.326) (1952): @x
-- `divides` y@ when @y@ can be built from @x@’s pieces by multiplying more in
-- around and between them. It’s the least preorder compatible with
-- `Data.Semigroup.<>` (so @x ≤ x'@ and @y ≤ y'@ give @x \<\> y ≤ x' \<\> y'@)
-- in which each factor is below its product. On lists it’s the subsequence
-- order of [Higman’s lemma](https://en.wikipedia.org/wiki/Higman%27s_lemma),
-- and on a commutative semigroup it’s ordinary divisibility.
--
-- The order asks whether some pieces exist, so it’s decidable only for some
-- semigroups. The class here is for those, with instances for the semigroups in
-- @base@. The module is meant to be imported qualified:
--
-- > import Data.Semigroup.Higman qualified as Higman
--
-- @since 99999
module Data.Semigroup.Higman
  ( PreOrd,
    divides,
  )
where

import "base" Data.Bool (Bool (False, True), (&&), (||))
import "base" Data.Eq (Eq, (/=), (==))
import "base" Data.Foldable (toList)
import "base" Data.Function (const)
import "base" Data.Functor.Identity (Identity (Identity))
import "base" Data.Kind (Constraint, Type)
import "base" Data.List (isSubsequenceOf)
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

-- | Higman’s divisibility order on a semigroup: @x `divides` y@ when
--   @x = x₁ \<\> … \<\> xₙ@ and
--   @y = u₀ \<\> x₁ \<\> u₁ \<\> … \<\> xₙ \<\> uₙ@, where any of the @uᵢ@ may be
--   absent.
--
--   `divides` should be a preorder in which @x `divides` (x \<\> y)@ and
--   @y `divides` (x \<\> y)@, and which is compatible with
--   `Data.Semigroup.<>`: when @x `divides` x'@ and @y `divides` y'@,
--   @(x \<\> y) `divides` (x' \<\> y')@.
--
-- >>> "ac" `divides` "abc"
-- True
-- >>> "ca" `divides` "abc"
-- False
-- >>> Max 3 `divides` Max (5 :: Int)
-- True
--
-- @since 99999
type PreOrd :: Type -> Constraint
class (Semigroup e) => PreOrd e where
  -- | Whether the first value divides the second.
  --
  -- @since 99999
  divides :: e -> e -> Bool

-- | @since 99999
instance (Eq a) => PreOrd [a] where
  divides = isSubsequenceOf

-- | @since 99999
instance (Eq a) => PreOrd (NonEmpty a) where
  divides x y = toList x `isSubsequenceOf` toList y

-- | @since 99999
instance PreOrd () where
  divides () () = True

-- | @since 99999
instance PreOrd (Monoid.Sum Natural) where
  divides (Monoid.Sum x) (Monoid.Sum y) = x <= y

-- | @since 99999
instance (Ord a) => PreOrd (Semigroup.Max a) where
  divides (Semigroup.Max x) (Semigroup.Max y) = x <= y

-- | @since 99999
instance (Ord a) => PreOrd (Semigroup.Min a) where
  divides (Semigroup.Min x) (Semigroup.Min y) = x >= y

-- | Everything divides 0, so it’s the top.
--
-- >>> Monoid.Product 3 `divides` Monoid.Product (12 :: Natural)
-- True
-- >>> Monoid.Product 5 `divides` Monoid.Product (12 :: Natural)
-- False
-- >>> Monoid.Product 5 `divides` Monoid.Product (0 :: Natural)
-- True
--
-- @since 99999
instance PreOrd (Monoid.Product Natural) where
  divides (Monoid.Product x) (Monoid.Product y) =
    y == 0 || x /= 0 && y `rem` x == 0

-- | As for @`Monoid.Product` `Natural`@, but signs don’t matter, since @-1@ is
--   a unit.
--
-- >>> Monoid.Product (-3) `divides` Monoid.Product (12 :: Integer)
-- True
--
-- @since 99999
instance PreOrd (Monoid.Product Integer) where
  divides (Monoid.Product x) (Monoid.Product y) =
    y == 0 || x /= 0 && y `rem` x == 0

-- | Everything, since @y = (y - x) + x@.
--
-- @since 99999
instance PreOrd (Monoid.Sum Integer) where
  divides _ _ = True

-- | `True` absorbs, so everything divides it.
--
-- >>> Monoid.Any True `divides` Monoid.Any False
-- False
--
-- @since 99999
instance PreOrd Monoid.Any where
  divides (Monoid.Any x) (Monoid.Any y) = x <= y

-- | `False` absorbs, so everything divides it.
--
-- >>> Monoid.All False `divides` Monoid.All True
-- False
--
-- @since 99999
instance PreOrd Monoid.All where
  divides (Monoid.All x) (Monoid.All y) = y <= x

-- | `Data.Ord.LT` and `Data.Ord.GT` absorb, so everything divides them, and
--   only `EQ` divides `EQ`.
--
-- >>> GT `divides` LT
-- True
-- >>> GT `divides` EQ
-- False
--
-- @since 99999
instance PreOrd Ordering where
  divides x y = y /= EQ || x == EQ

-- | `Data.Maybe.Nothing` is the unit, so it divides everything, and
--   `Data.Maybe.Just` divides as its contents do.
--
-- >>> Just "ac" `divides` Just "abc"
-- True
-- >>> Just "b" `divides` Nothing
-- False
--
-- @since 99999
instance (PreOrd e) => PreOrd (Maybe e) where
  divides x y = maybe True (\x' -> maybe False (divides x') y) x

-- | Everything, since @y = y \<\> x@.
--
-- @since 99999
instance PreOrd (Semigroup.First a) where
  divides _ _ = True

-- | Everything, since @y = x \<\> y@.
--
-- @since 99999
instance PreOrd (Semigroup.Last a) where
  divides _ _ = True

-- | A `Data.Maybe.Just` absorbs, so everything divides it, and
--   @`Monoid.First` `Data.Maybe.Nothing`@ is divided only by itself.
--
-- >>> Monoid.First (Just 'a') `divides` Monoid.First Nothing
-- False
--
-- @since 99999
instance PreOrd (Monoid.First a) where
  divides (Monoid.First x) (Monoid.First y) =
    maybe (isNothing x) (const True) y

-- | A `Data.Maybe.Just` absorbs, so everything divides it, and
--   @`Monoid.Last` `Data.Maybe.Nothing`@ is divided only by itself.
--
-- @since 99999
instance PreOrd (Monoid.Last a) where
  divides (Monoid.Last x) (Monoid.Last y) =
    maybe (isNothing x) (const True) y

-- | The underlying order, since reversing the operation reverses each
--   decomposition.
--
-- @since 99999
instance (PreOrd e) => PreOrd (Dual e) where
  divides (Monoid.Dual x) (Monoid.Dual y) = divides x y

-- | @since 99999
instance (PreOrd e) => PreOrd (Down e) where
  divides (Down x) (Down y) = divides x y

-- | @since 99999
instance (PreOrd e) => PreOrd (Identity e) where
  divides (Identity x) (Identity y) = divides x y

-- | @since 99999
instance PreOrd (Proxy e) where
  divides Proxy Proxy = True

-- | The product order. It satisfies the laws for any semigroups, but it’s
--   exactly Higman’s order only for monoids: otherwise, the pieces multiplied
--   in must be absent in every component or in none.
--
-- >>> ("b", Monoid.Sum 2) `divides` ("abc", Monoid.Sum (3 :: Natural))
-- True
--
-- @since 99999
instance (PreOrd a, PreOrd b) => PreOrd (a, b) where
  divides (x, x') (y, y') = divides x y && divides x' y'

-- | The product order, as for pairs.
--
-- @since 99999
instance (PreOrd a, PreOrd b, PreOrd c) => PreOrd (a, b, c) where
  divides (x, x', x'') (y, y', y'') =
    divides x y && divides x' y' && divides x'' y''

-- | The product order, as for pairs.
--
-- @since 99999
instance
  (PreOrd a, PreOrd b, PreOrd c, PreOrd d) =>
  PreOrd (a, b, c, d)
  where
  divides (x, x', x'', x''') (y, y', y'', y''') =
    divides x y
      && divides x' y'
      && divides x'' y''
      && divides x''' y'''
