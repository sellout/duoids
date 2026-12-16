{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Trustworthy #-}

-- |
-- Copyright: 2026 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- @since 99999
module Test.Semigroup.Higman
  ( validate,
  )
where

import safe "base" Control.Applicative ((<*>))
import safe "base" Control.Applicative qualified as Base (pure)
import safe "base" Control.Category (id, (.))
import safe "base" Control.Monad ((=<<))
import safe "base" Data.Bool (not, (&&), (||))
import safe "base" Data.Foldable (elem)
import safe "base" Data.Function (($))
import safe "base" Data.Functor (fmap, (<$>))
import safe "base" Data.List.NonEmpty (NonEmpty)
import safe "base" Data.Maybe (Maybe, maybe)
import safe "base" Data.Semigroup (Semigroup, sconcat, (<>))
import safe "base" Data.String (String)
import safe "base" Data.Tuple (fst)
import safe "base" Data.Typeable (Typeable, showsTypeRep, typeRep)
import safe "base" Text.Show (Show)
import safe "duoids" Data.Semigroup.Higman qualified as Higman
import "hedgehog" Hedgehog qualified
import "hedgehog" Hedgehog.Gen qualified as Gen
import "hedgehog" Hedgehog.Internal.Property qualified as Hedgehog
  ( GroupName (GroupName),
  )
import "hedgehog" Hedgehog.Range qualified as Range
import safe "this" Test.Gen qualified as TestGen

showType :: (Typeable a) => proxy a -> String
showType a =
  let typeStr = showsTypeRep (typeRep a) ""
   in if ' ' `elem` typeStr
        then "(" <> typeStr <> ")"
        else typeStr

-- | @x₁ `<>` … `<>` xₙ@ and @u₀ `<>` x₁ `<>` u₁ `<>` … `<>` xₙ `<>` uₙ@, from the
--   pieces @xᵢ@ and the optional @uᵢ@, so that the first divides the second.
scattered :: (Semigroup e) => Maybe e -> NonEmpty (e, Maybe e) -> (e, e)
scattered u0 pieces =
  ( sconcat $ fmap fst pieces,
    maybe id (<>) u0 . sconcat $ fmap (\(x, u) -> maybe x (x <>) u) pieces
  )

-- | A property group that checks the `Higman.PreOrd` laws for a type.
--   Transitivity’s premises are drawn at random, so the generator should
--   produce small values, for them to hold often enough. The others are built
--   by multiplying in pieces around and between, so that they hold.
--
-- @since 99999
validate ::
  forall e.
  (Higman.PreOrd e, Show e, Typeable e) =>
  Hedgehog.Gen e ->
  Hedgehog.Group
validate genE =
  let genPiece = TestGen.maybe genE
      divisible = do
        u0 <- Hedgehog.forAll genPiece
        pieces <-
          Hedgehog.forAll . Gen.nonEmpty (Range.constant 1 3) $
            (,) <$> genE <*> genPiece
        Base.pure $ scattered u0 pieces
   in Hedgehog.Group
        (Hedgehog.GroupName $ "Higman.PreOrd " <> showType genE)
        [ ( "reflexivity",
            Hedgehog.property $
              Hedgehog.assert . (\x -> x `Higman.divides` x)
                =<< Hedgehog.forAll genE
          ),
          ( "transitivity",
            Hedgehog.property do
              x <- Hedgehog.forAll genE
              y <- Hedgehog.forAll genE
              z <- Hedgehog.forAll genE
              Hedgehog.assert $
                not (x `Higman.divides` y && y `Higman.divides` z)
                  || x `Higman.divides` z
          ),
          ( "divides multiples",
            Hedgehog.property do
              (x, x') <- divisible
              Hedgehog.assert $ x `Higman.divides` x'
          ),
          ( "compatibility",
            Hedgehog.property do
              (x, x') <- divisible
              (y, y') <- divisible
              Hedgehog.assert $
                not (x `Higman.divides` x' && y `Higman.divides` y')
                  || (x <> y) `Higman.divides` (x' <> y')
          )
        ]
{-# INLINEABLE validate #-}
