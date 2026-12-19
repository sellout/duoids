{-# LANGUAGE CPP #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE UndecidableInstances #-}
#if MIN_VERSION_base(4, 20, 0)
-- Since base 4.20, `Foreign.C.Types` re-exports @ghc-internal@ without a Safe
-- Haskell pragma, so it’s only inferred @Safe@.
{-# OPTIONS_GHC -Wno-inferred-safe-imports #-}
#endif

-- |
-- Copyright: 2026 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- Integral types without negative values.
--
-- @since 99999
module Numeric.Unsigned
  ( UnsignedIntegral,
  )
where

import "base" Data.Int (Int, Int16, Int32, Int64, Int8)
import "base" Data.Kind (Constraint, Type)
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
import "base" GHC.TypeError (ErrorMessage (Text), TypeError)
import "base" Numeric.Natural (Natural)
import "base" Prelude (Integer, Integral)

-- | Integral types with no negative values.
--
-- @since 99999
type UnsignedIntegral :: Type -> Constraint
class (Integral a) => UnsignedIntegral a

-- | @since 99999
instance UnsignedIntegral Natural

-- | @since 99999
instance UnsignedIntegral CBool

-- | @since 99999
instance UnsignedIntegral CSize

-- | @since 99999
instance UnsignedIntegral CUChar

-- | @since 99999
instance UnsignedIntegral CUInt

-- | @since 99999
instance UnsignedIntegral CUIntMax

-- | @since 99999
instance UnsignedIntegral CUIntPtr

-- | @since 99999
instance UnsignedIntegral CULLong

-- | @since 99999
instance UnsignedIntegral CULong

-- | @since 99999
instance UnsignedIntegral CUShort

-- | @since 99999
instance UnsignedIntegral Word

-- | @since 99999
instance UnsignedIntegral Word16

-- | @since 99999
instance UnsignedIntegral Word32

-- | @since 99999
instance UnsignedIntegral Word64

-- | @since 99999
instance UnsignedIntegral Word8

-- | @since 99999
instance UnsignedIntegral WordPtr

-- | @since 99999
instance
  (TypeError ('Text "‘Int’ is signed")) =>
  UnsignedIntegral Int

-- | @since 99999
instance
  (TypeError ('Text "‘Int16’ is signed")) =>
  UnsignedIntegral Int16

-- | @since 99999
instance
  (TypeError ('Text "‘Int32’ is signed")) =>
  UnsignedIntegral Int32

-- | @since 99999
instance
  (TypeError ('Text "‘Int64’ is signed")) =>
  UnsignedIntegral Int64

-- | @since 99999
instance
  (TypeError ('Text "‘Int8’ is signed")) =>
  UnsignedIntegral Int8

-- | @since 99999
instance
  (TypeError ('Text "‘Integer’ is signed")) =>
  UnsignedIntegral Integer
