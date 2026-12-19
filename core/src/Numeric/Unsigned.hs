{-# LANGUAGE CPP #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE UndecidableInstances #-}
-- The contexts on the POSIX instances look redundant, but they keep a POSIX
-- type out of the class where it’s signed.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
#if MIN_VERSION_base(4, 20, 0)
-- Since base 4.20, `Foreign.C.Types` and `System.Posix.Types` re-export
-- @ghc-internal@ without a Safe Haskell pragma, so they’re only inferred
-- @Safe@.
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

-- Defines the @HTYPE_@ macros that @base@ uses to decide which POSIX types
-- exist and what they’re represented as.
#include "HsBaseConfig.h"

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
import "base" System.Posix.Types qualified as Posix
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

-- Each POSIX type exists only where @base@ defines its @HTYPE_@ macro, and is
-- unsigned only where its representation is. So these instances are conditional
-- on both. Types POSIX requires to be signed (@off_t@, @pid_t@, etc.) are
-- omitted.

#if defined(HTYPE_CLOCKID_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_CLOCKID_T) =>
  UnsignedIntegral Posix.CClockId
#endif

#if defined(HTYPE_DEV_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_DEV_T) =>
  UnsignedIntegral Posix.CDev
#endif

#if defined(HTYPE_FSBLKCNT_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_FSBLKCNT_T) =>
  UnsignedIntegral Posix.CFsBlkCnt
#endif

#if defined(HTYPE_FSFILCNT_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_FSFILCNT_T) =>
  UnsignedIntegral Posix.CFsFilCnt
#endif

#if defined(HTYPE_GID_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_GID_T) =>
  UnsignedIntegral Posix.CGid
#endif

#if defined(HTYPE_ID_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_ID_T) =>
  UnsignedIntegral Posix.CId
#endif

#if defined(HTYPE_INO_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_INO_T) =>
  UnsignedIntegral Posix.CIno
#endif

#if defined(HTYPE_KEY_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_KEY_T) =>
  UnsignedIntegral Posix.CKey
#endif

#if defined(HTYPE_MODE_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_MODE_T) =>
  UnsignedIntegral Posix.CMode
#endif

#if defined(HTYPE_NFDS_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_NFDS_T) =>
  UnsignedIntegral Posix.CNfds
#endif

#if defined(HTYPE_NLINK_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_NLINK_T) =>
  UnsignedIntegral Posix.CNlink
#endif

#if defined(HTYPE_RLIM_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_RLIM_T) =>
  UnsignedIntegral Posix.CRLim
#endif

#if defined(HTYPE_SOCKLEN_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_SOCKLEN_T) =>
  UnsignedIntegral Posix.CSocklen
#endif

#if defined(HTYPE_TCFLAG_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_TCFLAG_T) =>
  UnsignedIntegral Posix.CTcflag
#endif

#if defined(HTYPE_UID_T)
-- | @since 99999
instance
  (UnsignedIntegral HTYPE_UID_T) =>
  UnsignedIntegral Posix.CUid
#endif
