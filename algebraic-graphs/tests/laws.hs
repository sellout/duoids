{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE TypeApplications #-}
-- TODO: Remove this once yaya-hedgehog has improved recursive generators.
{-# OPTIONS_GHC -fplugin-opt=NoRecursion:ignore-decls:genGraph #-}

-- |
-- Copyright: 2024 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
module Main (main) where

import safe "algebraic-graph-duoids" Algebra.Graph.Duoid.Orphans ()
import "algebraic-graphs" Algebra.Graph
  ( Graph (Connect, Empty, Overlay, Vertex),
    foldg,
  )
import "algebraic-graphs" Algebra.Graph.AdjacencyIntMap (AdjacencyIntMap)
import "algebraic-graphs" Algebra.Graph.AdjacencyMap (AdjacencyMap)
import "algebraic-graphs" Algebra.Graph.Class qualified as Class
import "algebraic-graphs" Algebra.Graph.Example.Todo (Todo)
import "algebraic-graphs" Algebra.Graph.Labelled qualified as Labelled (Graph)
import "algebraic-graphs" Algebra.Graph.Labelled.AdjacencyMap qualified as Labelled
  ( AdjacencyMap,
  )
import "algebraic-graphs" Algebra.Graph.Relation (Relation)
import "algebraic-graphs" Algebra.Graph.Relation.Preorder (PreorderRelation)
import "algebraic-graphs" Algebra.Graph.Relation.Reflexive (ReflexiveRelation)
import "algebraic-graphs" Algebra.Graph.Relation.Symmetric qualified as Symmetric
  ( Relation,
  )
import "algebraic-graphs" Algebra.Graph.Relation.Transitive (TransitiveRelation)
import safe "base" Control.Applicative (pure, (<*>))
import safe "base" Control.Category ((.))
import safe "base" Data.Function (($))
import safe "base" Data.Functor (fmap, (<$>))
import safe "base" Data.Monoid (Any)
import safe "base" Data.Word (Word8)
import safe "base" System.IO (IO)
import safe "duoids-hedgehog" Test.Duoid qualified as Duoid
import safe "duoids-hedgehog" Test.Semigroup.Green qualified as Green
import safe "duoids-hedgehog" Test.Semigroup.Higman qualified as Higman
import "hedgehog" Hedgehog qualified
import "hedgehog" Hedgehog.Gen qualified as Gen
import safe "hedgehog" Hedgehog.Main qualified as Hedgehog
import "hedgehog" Hedgehog.Range qualified as Range

genGraph :: (Hedgehog.MonadGen m) => m a -> m (Graph a)
genGraph genA =
  Gen.recursive
    Gen.choice
    [ pure Empty,
      Vertex <$> genA
    ]
    [ Overlay <$> genGraph genA <*> genGraph genA,
      Connect <$> genGraph genA <*> genGraph genA
    ]

-- | Any graph type, built from a generated `Graph`.
genAs :: (Class.Graph g) => Hedgehog.Gen (Class.Vertex g) -> Hedgehog.Gen g
genAs = fmap (foldg Class.empty Class.vertex Class.overlay Class.connect) . genGraph

-- | Checks the duoid and `Data.Semigroup.Higman.PreOrd` laws for graphs.
--
-- @since 0.0.1
main :: IO ()
main =
  Hedgehog.defaultMain $
    fmap
      Hedgehog.checkParallel
      [ Duoid.validateNormal @(Graph Word8) . genGraph $
          Gen.word8 Range.linearBounded,
        Duoid.validateNormal @AdjacencyIntMap . genAs $
          Gen.int Range.linearBounded,
        Duoid.validateNormal @(AdjacencyMap Word8) . genAs $
          Gen.word8 Range.linearBounded,
        Duoid.validateNormal @(Relation Word8) . genAs $
          Gen.word8 Range.linearBounded,
        Duoid.validateNormal @(Symmetric.Relation Word8) . genAs $
          Gen.word8 Range.linearBounded,
        Duoid.validateNormal @(TransitiveRelation Word8) . genAs $
          Gen.word8 Range.linearBounded,
        Duoid.validateNormal @(ReflexiveRelation Word8) . genAs $
          Gen.word8 Range.linearBounded,
        Duoid.validateNormal @(PreorderRelation Word8) . genAs $
          Gen.word8 Range.linearBounded,
        Duoid.validateNormal @(Todo Word8) . genAs $
          Gen.word8 Range.linearBounded,
        Duoid.validateNormal @(Labelled.AdjacencyMap Any Word8) . genAs $
          Gen.word8 Range.linearBounded,
        Duoid.validateNormal @(Labelled.Graph Any Word8) . genAs $
          Gen.word8 Range.linearBounded,
        -- Few vertices, so that random graphs are often subgraphs of each other.
        Higman.validate @(Graph Word8) . genGraph . Gen.word8 $ Range.constant 0 2,
        Higman.validate @AdjacencyIntMap . genAs . Gen.int $ Range.constant 0 2,
        Higman.validate @(AdjacencyMap Word8) . genAs . Gen.word8 $
          Range.constant 0 2,
        Higman.validate @(Relation Word8) . genAs . Gen.word8 $
          Range.constant 0 2,
        Higman.validate @(Symmetric.Relation Word8) . genAs . Gen.word8 $
          Range.constant 0 2,
        Higman.validate @(Labelled.AdjacencyMap Any Word8) . genAs . Gen.word8 $
          Range.constant 0 2,
        Higman.validate @(Labelled.Graph Any Word8) . genAs . Gen.word8 $
          Range.constant 0 2,
        Green.validate @(Graph Word8) . genGraph . Gen.word8 $ Range.constant 0 2,
        Green.validate @AdjacencyIntMap . genAs . Gen.int $ Range.constant 0 2,
        Green.validate @(AdjacencyMap Word8) . genAs . Gen.word8 $
          Range.constant 0 2,
        Green.validate @(Relation Word8) . genAs . Gen.word8 $
          Range.constant 0 2,
        Green.validate @(Symmetric.Relation Word8) . genAs . Gen.word8 $
          Range.constant 0 2,
        Green.validate @(Labelled.AdjacencyMap Any Word8) . genAs . Gen.word8 $
          Range.constant 0 2,
        Green.validate @(Labelled.Graph Any Word8) . genAs . Gen.word8 $
          Range.constant 0 2
      ]
