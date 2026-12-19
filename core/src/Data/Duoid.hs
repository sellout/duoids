{-# LANGUAGE CPP #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -fplugin-opt=NoRecursion:ignore-methods:sconcat #-}
#if MIN_VERSION_base(4, 20, 0)
-- Since base 4.20, `Foreign.C.Types` and `System.Posix.Types` re-export
-- @ghc-internal@ without a Safe Haskell pragma, so they’re only inferred
-- safe.
{-# OPTIONS_GHC -Wno-inferred-safe-imports #-}
#endif
#if MIN_VERSION_GLASGOW_HASKELL(9, 14, 1, 0)
-- Starting with GHC 9.14, `UnsignedIntegral` on the POSIX types is seen as
-- redundant.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
#endif

-- |
-- Copyright: 2024 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- ## resources
--
-- - https://blogs.ncl.ac.uk/andreymokhov/united-monoids/
module Data.Duoid
  ( Duoid,
    Normal,
    Par (Par),
    getPar,
    Seq (Seq),
    getSeq,
    pempty,
    sempty,
    (|-|),
    (>->),
    LaxOrd,
    laxLE,
    rationalLE,
    pfold,
    sfold,
    pfoldMap,
    sfoldMap,
  )
where

-- Defines the @HTYPE_@ macros that @base@ uses to decide which POSIX types
-- exist.
#include "HsBaseConfig.h"

import "base" Control.Applicative (liftA2)
import "base" Control.Category ((.))
import "base" Data.Bool (Bool, bool, (&&), (||))
import "base" Data.Eq (Eq, (/=), (==))
import "base" Data.Foldable (Foldable, foldMap)
import "base" Data.Function (const, ($))
import "base" Data.Functor (Functor)
import "base" Data.Kind (Constraint, Type)
import "base" Data.Monoid (Monoid, mempty)
import "base" Data.Ord (Ord, max, (<), (<=))
import "base" Data.Ratio (Ratio, Rational)
import "base" Data.Semigroup
  ( Semigroup,
    stimes,
    stimesIdempotentMonoid,
    stimesMonoid,
    (<>),
  )
import "base" Data.Traversable (Traversable)
import "base" Data.Word (Word, Word16, Word32, Word64, Word8)
import "base" Foreign.C.Types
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
import "base" Foreign.Ptr (WordPtr)
import "base" GHC.Real (infinity)
import "base" Numeric.Natural (Natural)
import "base" System.Posix.Types qualified as Posix
import "base" Text.Read (Read)
import "base" Text.Show (Show)
import "this" Data.Monoid.Commutative (Comm (Comm))
import "this" Numeric.Unsigned (UnsignedIntegral)
import "base" Prelude (Bounded, Num, maxBound, minBound, (+))

-- $setup
-- >>> import "base" Data.Ord ((<=))
-- >>> import "base" GHC.Real (infinity)
-- >>> import "base" Numeric.Natural (Natural)

-- | A wrapper to allow specifying a `Monoid` for the parallel (♢) component of
--   a `Duoid`.
--
-- @since 0.0.1
type Par :: Type -> Type
newtype Par a = Par
  { -- | Unwraps a `Par`.
    --
    -- @since 0.0.1
    getPar :: a
  }
  deriving stock (Eq, Ord, Read, Show, Functor, Foldable, Traversable)

-- | A wrapper to allow specifying a `Monoid` for the sequential (★) component
--   of a `Duoid`.
--
-- @since 0.0.1
type Seq :: Type -> Type
newtype Seq a = Seq
  { -- | Unwraps a `Seq`.
    --
    -- @since 0.0.1
    getSeq :: a
  }
  deriving stock (Eq, Ord, Read, Show, Functor, Foldable, Traversable)

-- | Instances for `Duoid` are automatically coalesced from the respective
--   @`Monoid` `.` `value Par`@ and @`Monoid` `.` `value Seq`@ instances.
--
-- @since 0.0.1
type Duoid :: Type -> Constraint
class (Monoid (Par a), Monoid (Seq a)) => Duoid a

-- | The automatic `Duoid` instance. This is overlappable in case it doesn’t
--   suffice in specific cases.
--
-- @since 0.0.1
instance {-# OVERLAPPABLE #-} (Monoid (Par a), Monoid (Seq a)) => Duoid a

-- | A duoid where there is a natural transformation between the parallel and
--   sequential units. In this category, that is when the units are identical.
--
-- @since 0.0.1
type Normal :: Type -> Constraint
class (Duoid a) => Normal a

-- | The laxity of a `Duoid`: interchange and the unit laws hold only up to
--   `laxLE`, not exactly. With it, a `Duoid` is a lax duoid in preorders: a
--   [thin](https://ncatlab.org/nlab/show/thin+category) [duoidal
--   category](https://ncatlab.org/nlab/show/duoidal+category) whose monoidal
--   structures are strict.
--
--   `laxLE` should be a [preorder](https://ncatlab.org/nlab/show/preorder), and
--   `|-|` and `>->` should be
--   [monotone](https://ncatlab.org/nlab/show/monotone+function) in it.
--
--   The default is the natural order of an idempotent `|-|`, as for a
--   [join-semilattice](https://en.wikipedia.org/wiki/Semilattice): @x@ is below
--   @y@ when @x `|-|` y `==` y@. It’s a preorder only when `|-|` is
--   [idempotent](https://ncatlab.org/nlab/show/idempotent), so other instances
--   must define `laxLE`.
--
-- >>> (3 :: Natural) `laxLE` 5
-- True
--
-- @since 99999
type LaxOrd :: Type -> Constraint
class (Duoid a) => LaxOrd a where
  -- | Whether the first value is below the second.
  --
  -- @since 99999
  laxLE :: a -> a -> Bool
  default laxLE :: (Eq a) => a -> a -> Bool
  laxLE x y = x |-| y == y

-- | The parallel unit of a `Duoid`
--
-- @since 0.0.1
pempty :: (Duoid a) => a
pempty = getPar mempty

-- | The sequential unit of a `Duoid`.
--
-- @since 0.0.1
sempty :: (Duoid a) => a
sempty = getSeq mempty

-- | The parallel operation of a `Duoid`.
--
-- @since 0.0.1
(|-|) :: (Duoid a) => a -> a -> a
x |-| y = getPar (Par x <> Par y)

-- | The sequential operation of a `Duoid`.
--
--  __NOTE__: The visual of the operator is slightly misleading. It’s intended
--            to indicate sequentiality, but in this category, it’s not quite
--            like in the case of endofunctors. For example, with algebraic
--            graphs, the parallel operation is @overlay@, and the sequential
--            operation is @connect@, but for an undirected graph, @connect@ is
--            still commutative, so @x `>->` y@ and @y `>->` x@ are equivalent.
--
-- @since 0.0.1
(>->) :: (Duoid a) => a -> a -> a
x >-> y = getSeq (Seq x <> Seq y)

-- | Combines the elements of a structure with `|-|`.
--
-- @since 99999
pfold :: (Foldable t, Duoid a) => t a -> a
pfold = getPar . foldMap Par

-- | Combines the elements of a structure with `>->`.
--
-- @since 99999
sfold :: (Foldable t, Duoid a) => t a -> a
sfold = getSeq . foldMap Seq

-- | Maps each element of a structure into a `Duoid`, and combines the results
--   with `|-|`.
--
-- @since 99999
pfoldMap :: (Foldable t, Duoid d) => (a -> d) -> t a -> d
pfoldMap f = getPar . foldMap (Par . f)

-- | Maps each element of a structure into a `Duoid`, and combines the results
--   with `>->`.
--
-- @since 99999
sfoldMap :: (Foldable t, Duoid d) => (a -> d) -> t a -> d
sfoldMap f = getSeq . foldMap (Seq . f)

-- |
--
-- @since 0.0.1
instance (Monoid a) => Semigroup (Par (Comm a)) where
  Par (Comm x) <> Par (Comm y) = Par . Comm $ x <> y
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Monoid a) => Monoid (Par (Comm a)) where
  mempty = Par $ Comm mempty

-- |
--
-- @since 0.0.1
instance (Monoid a) => Semigroup (Seq (Comm a)) where
  Seq (Comm x) <> Seq (Comm y) = Seq . Comm $ x <> y
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Monoid a) => Monoid (Seq (Comm a)) where
  mempty = Seq $ Comm mempty

-- | Equality, since the laws hold exactly.
--
-- @since 99999
instance (Eq a, Monoid a) => LaxOrd (Comm a) where
  laxLE = (==)

-- | @since 99999
instance (Monoid a) => Normal (Comm a)

-- max-plus duoids

-- | Maximum.
--
-- @since 0.0.1
instance
  {-# OVERLAPPABLE #-}
  (Bounded a, UnsignedIntegral a) =>
  Semigroup (Par a)
  where
  Par x <> Par y = Par $ max x y
  stimes = stimesIdempotentMonoid

-- | Maximum.
--
-- @since 0.0.1
instance
  {-# OVERLAPPABLE #-}
  (Bounded a, UnsignedIntegral a) =>
  Monoid (Par a)
  where
  mempty = Par minBound

-- | Addition that stops at `maxBound`. It’s only correct for unsigned types,
--   where a sum can’t fall below `minBound`. Even if this supported signed
--   types, it couldn’t be associative on them.
saturatingAdd :: (Bounded a, Num a, Ord a) => a -> a -> a
saturatingAdd x y =
  let z = x + y
   in if z < x then maxBound else z

-- | Saturating addition.
--
-- >>> getSeq $ Seq (200 :: Word8) <> Seq 100
-- 255
--
-- @since 0.0.1
instance
  {-# OVERLAPPABLE #-}
  (Bounded a, UnsignedIntegral a) =>
  Semigroup (Seq a)
  where
  Seq x <> Seq y = Seq $ saturatingAdd x y
  stimes = stimesMonoid

-- | Saturating addition.
--
-- @since 0.0.1
instance
  {-# OVERLAPPABLE #-}
  (Bounded a, UnsignedIntegral a) =>
  Monoid (Seq a)
  where
  mempty = Seq 0

-- | Maximum.
--
-- @since 0.0.1
instance Semigroup (Par (Ratio Natural)) where
  Par x <> Par y = Par $ max x y
  stimes = stimesIdempotentMonoid

-- | Maximum.
--
-- @since 0.0.1
instance Monoid (Par (Ratio Natural)) where
  mempty = Par 0

-- | Addition.
--
-- @since 0.0.1
instance Semigroup (Seq (Ratio Natural)) where
  Seq x <> Seq y = Seq $ x + y
  stimes = stimesMonoid

-- | Addition.
--
-- @since 0.0.1
instance Monoid (Seq (Ratio Natural)) where
  mempty = Seq 0

-- | The order on `Rational` extended with the infinities, which @`Ord`
--   `Rational`@ misorders
--   (https://gitlab.haskell.org/ghc/ghc/-/work_items/2076).
--
-- @since 99999
rationalLE :: Rational -> Rational -> Bool
rationalLE x y =
  x == -infinity || y == infinity || x /= infinity && y /= -infinity && x <= y

-- | Maximum, extended to the infinities.
--
-- @since 0.0.1
instance Semigroup (Par Rational) where
  Par x <> Par y = Par . bool x y $ rationalLE x y
  stimes = stimesIdempotentMonoid

-- | Maximum, extended to the infinities.
--
-- @since 0.0.1
instance Monoid (Par Rational) where
  mempty = Par (-infinity)

-- | Addition, including infinities. @-∞@ absorbs everything, including @∞@;
--   letting @-∞ + ∞@ be anything finite breaks associativity.
--
-- @since 0.0.1
instance Semigroup (Seq Rational) where
  Seq x <> Seq y =
    Seq $
      if x == -infinity || y == -infinity
        then -infinity
        else
          if x == infinity || y == infinity
            then infinity
            else x + y
  stimes = stimesMonoid

-- | Addition, including infinities.
--
-- @since 0.0.1
instance Monoid (Seq Rational) where
  mempty = Seq 0

-- | This is the max-plus duoid
--
-- @since 0.0.1
instance Duoid Rational

-- | The numeric order, extended to the infinities.
--
--  __NOTE__: Because the @default@ uses `|-|` in the ordering, it corrects the
--            order of the infinities as @`Semigroup` (`Par` `Rational`)@ does:
--
-- >>> infinity <= (-infinity :: Rational)
-- True
-- >>> infinity `laxLE` (-infinity :: Rational)
-- False
--
-- @since 99999
instance LaxOrd Rational

-- |
--
-- @since 0.0.1
instance Semigroup (Par Natural) where
  Par x <> Par y = Par $ max x y
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance Monoid (Par Natural) where
  mempty = Par 0

-- |
--
-- @since 0.0.1
instance Semigroup (Seq Natural) where
  Seq x <> Seq y = Seq $ x + y
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance Monoid (Seq Natural) where
  mempty = Seq 0

-- | This is the max-plus duoid.
--
-- @since 0.0.1
instance Normal Natural

-- | The numeric order.
--
-- @since 99999
instance LaxOrd Natural

-- | This is the max-plus duoid.
--
-- @since 0.0.1
instance Normal (Ratio Natural)

-- | The numeric order.
--
-- @since 99999
instance LaxOrd (Ratio Natural)

-- | This is the max-plus duoid.
--
-- @since 0.0.1
instance Normal Word

-- | The numeric order.
--
-- @since 99999
instance LaxOrd Word

-- | This is the max-plus duoid.
--
-- @since 0.0.1
instance Normal Word16

-- | The numeric order.
--
-- @since 99999
instance LaxOrd Word16

-- | This is the max-plus duoid.
--
-- @since 0.0.1
instance Normal Word32

-- | The numeric order.
--
-- @since 99999
instance LaxOrd Word32

-- | This is the max-plus duoid.
--
-- @since 0.0.1
instance Normal Word64

-- | The numeric order.
--
-- @since 99999
instance LaxOrd Word64

-- | This is the max-plus duoid.
--
-- @since 0.0.1
instance Normal Word8

-- | The numeric order.
--
-- @since 99999
instance LaxOrd Word8

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal CBool

-- | The numeric order.
--
-- @since 99999
instance LaxOrd CBool

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal CSize

-- | The numeric order.
--
-- @since 99999
instance LaxOrd CSize

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal CUChar

-- | The numeric order.
--
-- @since 99999
instance LaxOrd CUChar

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal CUInt

-- | The numeric order.
--
-- @since 99999
instance LaxOrd CUInt

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal CUIntMax

-- | The numeric order.
--
-- @since 99999
instance LaxOrd CUIntMax

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal CUIntPtr

-- | The numeric order.
--
-- @since 99999
instance LaxOrd CUIntPtr

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal CULLong

-- | The numeric order.
--
-- @since 99999
instance LaxOrd CULLong

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal CULong

-- | The numeric order.
--
-- @since 99999
instance LaxOrd CULong

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal CUShort

-- | The numeric order.
--
-- @since 99999
instance LaxOrd CUShort

-- | This is the max-plus duoid.
--
-- @since 99999
instance Normal WordPtr

-- | The numeric order.
--
-- @since 99999
instance LaxOrd WordPtr

-- Each POSIX type exists only where @base@ defines its @HTYPE_@ macro, so these
-- instances are conditional on it. And these instances can only exist if the
-- POSIX type happens to be unsigned on this particular platform, so the
-- constraints aren’t redundant.

#if defined(HTYPE_CLOCKID_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CClockId) => Normal Posix.CClockId

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CClockId) => LaxOrd Posix.CClockId
#endif

#if defined(HTYPE_DEV_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CDev) => Normal Posix.CDev

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CDev) => LaxOrd Posix.CDev
#endif

#if defined(HTYPE_FSBLKCNT_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CFsBlkCnt) => Normal Posix.CFsBlkCnt

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CFsBlkCnt) => LaxOrd Posix.CFsBlkCnt
#endif

#if defined(HTYPE_FSFILCNT_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CFsFilCnt) => Normal Posix.CFsFilCnt

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CFsFilCnt) => LaxOrd Posix.CFsFilCnt
#endif

#if defined(HTYPE_GID_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CGid) => Normal Posix.CGid

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CGid) => LaxOrd Posix.CGid
#endif

#if defined(HTYPE_ID_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CId) => Normal Posix.CId

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CId) => LaxOrd Posix.CId
#endif

#if defined(HTYPE_INO_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CIno) => Normal Posix.CIno

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CIno) => LaxOrd Posix.CIno
#endif

#if defined(HTYPE_KEY_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CKey) => Normal Posix.CKey

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CKey) => LaxOrd Posix.CKey
#endif

#if defined(HTYPE_MODE_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CMode) => Normal Posix.CMode

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CMode) => LaxOrd Posix.CMode
#endif

#if defined(HTYPE_NFDS_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CNfds) => Normal Posix.CNfds

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CNfds) => LaxOrd Posix.CNfds
#endif

#if defined(HTYPE_NLINK_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CNlink) => Normal Posix.CNlink

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CNlink) => LaxOrd Posix.CNlink
#endif

#if defined(HTYPE_RLIM_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CRLim) => Normal Posix.CRLim

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CRLim) => LaxOrd Posix.CRLim
#endif

#if defined(HTYPE_SOCKLEN_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CSocklen) => Normal Posix.CSocklen

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CSocklen) => LaxOrd Posix.CSocklen
#endif

#if defined(HTYPE_TCFLAG_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CTcflag) => Normal Posix.CTcflag

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CTcflag) => LaxOrd Posix.CTcflag
#endif

#if defined(HTYPE_UID_T)
-- | This is the max-plus duoid.
--
-- @since 99999
instance (UnsignedIntegral Posix.CUid) => Normal Posix.CUid

-- | The numeric order.
--
-- @since 99999
instance (UnsignedIntegral Posix.CUid) => LaxOrd Posix.CUid
#endif

-- tuples

-- |
--
-- @since 0.0.1
instance Semigroup (Par ()) where
  Par () <> Par () = Par ()
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance Monoid (Par ()) where
  mempty = Par ()

-- |
--
-- @since 0.0.1
instance Semigroup (Seq ()) where
  Seq () <> Seq () = Seq ()
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance Monoid (Seq ()) where
  mempty = Seq ()

-- |
--
-- @since 0.0.1
instance Normal ()

-- | @since 99999
instance LaxOrd ()

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b) => Semigroup (Par (a, b)) where
  Par (a, b) <> Par (a', b') = Par (a |-| a', b |-| b')
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b) => Monoid (Par (a, b)) where
  mempty = Par (pempty, pempty)

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b) => Semigroup (Seq (a, b)) where
  Seq (a, b) <> Seq (a', b') = Seq (a >-> a', b >-> b')
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b) => Monoid (Seq (a, b)) where
  mempty = Seq (sempty, sempty)

-- |
--
-- @since 0.0.1
instance (Normal a, Normal b) => Normal (a, b)

-- | The product order.
--
-- @since 99999
instance (LaxOrd a, LaxOrd b) => LaxOrd (a, b) where
  laxLE (a, b) (a', b') = laxLE a a' && laxLE b b'

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b, Duoid c) => Semigroup (Par (a, b, c)) where
  Par (a, b, c) <> Par (a', b', c') = Par (a |-| a', b |-| b', c |-| c')
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b, Duoid c) => Monoid (Par (a, b, c)) where
  mempty = Par (pempty, pempty, pempty)

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b, Duoid c) => Semigroup (Seq (a, b, c)) where
  Seq (a, b, c) <> Seq (a', b', c') = Seq (a >-> a', b >-> b', c >-> c')
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b, Duoid c) => Monoid (Seq (a, b, c)) where
  mempty = Seq (sempty, sempty, sempty)

-- |
--
-- @since 0.0.1
instance (Normal a, Normal b, Normal c) => Normal (a, b, c)

-- | The product order.
--
-- @since 99999
instance (LaxOrd a, LaxOrd b, LaxOrd c) => LaxOrd (a, b, c) where
  laxLE (a, b, c) (a', b', c') = laxLE a a' && laxLE b b' && laxLE c c'

-- |
--
-- @since 0.0.1
instance
  (Duoid a, Duoid b, Duoid c, Duoid d) =>
  Semigroup (Par (a, b, c, d))
  where
  Par (a, b, c, d) <> Par (a', b', c', d') =
    Par (a |-| a', b |-| b', c |-| c', d |-| d')
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b, Duoid c, Duoid d) => Monoid (Par (a, b, c, d)) where
  mempty = Par (pempty, pempty, pempty, pempty)

-- |
--
-- @since 0.0.1
instance
  (Duoid a, Duoid b, Duoid c, Duoid d) =>
  Semigroup (Seq (a, b, c, d))
  where
  Seq (a, b, c, d) <> Seq (a', b', c', d') =
    Seq (a >-> a', b >-> b', c >-> c', d >-> d')
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Duoid a, Duoid b, Duoid c, Duoid d) => Monoid (Seq (a, b, c, d)) where
  mempty = Seq (sempty, sempty, sempty, sempty)

-- |
--
-- @since 0.0.1
instance (Normal a, Normal b, Normal c, Normal d) => Normal (a, b, c, d)

-- | The product order.
--
-- @since 99999
instance (LaxOrd a, LaxOrd b, LaxOrd c, LaxOrd d) => LaxOrd (a, b, c, d) where
  laxLE (a, b, c, d) (a', b', c', d') =
    laxLE a a' && laxLE b b' && laxLE c c' && laxLE d d'

-- functions
--
-- These have no `LaxOrd`, since their order (pointwise) isn’t decidable.

-- |
--
-- @since 0.0.1
instance (Duoid b) => Semigroup (Par (a -> b)) where
  Par f <> Par g = Par $ liftA2 (|-|) f g
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Duoid b) => Monoid (Par (a -> b)) where
  mempty = Par $ const pempty

-- |
--
-- @since 0.0.1
instance (Duoid b) => Semigroup (Seq (a -> b)) where
  Seq f <> Seq g = Seq $ liftA2 (>->) f g
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Duoid b) => Monoid (Seq (a -> b)) where
  mempty = Seq $ const sempty

-- |
--
-- @since 0.0.1
instance (Normal b) => Normal (a -> b)
