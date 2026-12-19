{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Trustworthy #-}

-- |
-- Copyright: 2026 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
--
-- @since 99999
module Test.Semigroup.Green
  ( validate,
  )
where

import safe "base" Control.Category (id, (.))
import safe "base" Control.Monad ((=<<))
import safe "base" Data.Bool (not, (&&), (||))
import safe "base" Data.Foldable (elem)
import safe "base" Data.Function (($))
import safe "base" Data.Maybe (Maybe, maybe)
import safe "base" Data.Semigroup (Semigroup, (<>))
import safe "base" Data.String (String)
import safe "base" Data.Typeable (Typeable, showsTypeRep, typeRep)
import safe "base" Text.Show (Show)
import safe "duoids" Data.Semigroup.Green qualified as Green
import "hedgehog" Hedgehog qualified
import "hedgehog" Hedgehog.Gen qualified as Gen
import "hedgehog" Hedgehog.Internal.Property qualified as Hedgehog
  ( GroupName (GroupName),
  )

showType :: (Typeable a) => proxy a -> String
showType a =
  let typeStr = showsTypeRep (typeRep a) ""
   in if ' ' `elem` typeStr
        then "(" <> typeStr <> ")"
        else typeStr

-- | @u `<>` y `<>` v@, where either of @u@ and @v@ may be absent.
around :: (Semigroup e) => Maybe e -> Maybe e -> e -> e
around u v y = maybe id (<>) u $ maybe y (y <>) v

-- | A property group that checks the `Green.IdealOrd` laws for a type.
--   Transitivity’s premises are drawn at random, so the generator should
--   produce small values, for them to hold often enough.
--
-- @since 99999
validate ::
  forall e.
  (Green.IdealOrd e, Show e, Typeable e) =>
  Hedgehog.Gen e ->
  Hedgehog.Group
validate genE =
  let genCofactor = Gen.maybe genE
   in Hedgehog.Group
        (Hedgehog.GroupName $ "Green.IdealOrd " <> showType genE)
        [ ( "reflexivity",
            Hedgehog.property $
              Hedgehog.assert . (\x -> x `Green.hasFactor` x)
                =<< Hedgehog.forAll genE
          ),
          ( "factor",
            Hedgehog.property do
              y <- Hedgehog.forAll genE
              u <- Hedgehog.forAll genCofactor
              v <- Hedgehog.forAll genCofactor
              Hedgehog.assert $ around u v y `Green.hasFactor` y
          ),
          ( "transitivity",
            Hedgehog.property do
              x <- Hedgehog.forAll genE
              y <- Hedgehog.forAll genE
              z <- Hedgehog.forAll genE
              Hedgehog.assert $
                not (x `Green.hasFactor` y && y `Green.hasFactor` z)
                  || x `Green.hasFactor` z
          )
        ]
{-# INLINEABLE validate #-}
