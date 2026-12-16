{-# LANGUAGE Trustworthy #-}

-- |
-- Copyright: 2026 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- Generators that complement "Hedgehog.Gen".
--
-- @since 99999
module Test.Gen
  ( maybe,
  )
where

import safe "base" Control.Applicative (empty, pure)
import safe "base" Data.Functor ((<$>))
import safe "base" Data.Maybe (Maybe)
import "hedgehog" Hedgehog (MonadGen)
import "hedgehog" Hedgehog.Gen qualified as Gen

-- | Like `Gen.maybe`, but generates `Data.Maybe.Nothing` half the time at
--   every size. `Gen.maybe` makes it rarer as the size grows, which hides
--   failures that only occur on `Data.Maybe.Nothing`.
--
-- @since 99999
maybe :: (MonadGen m) => m a -> m (Maybe a)
maybe genA = Gen.choice [pure empty, pure <$> genA]
