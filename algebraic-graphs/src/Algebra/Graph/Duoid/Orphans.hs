{-# LANGUAGE Trustworthy #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -fplugin-opt=NoRecursion:ignore-methods:sconcat #-}

-- |
-- Copyright: 2024 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
module Algebra.Graph.Duoid.Orphans () where

import "algebraic-graphs" Algebra.Graph qualified as Graph
import "algebraic-graphs" Algebra.Graph qualified as Unlabeled (Graph)
import "algebraic-graphs" Algebra.Graph.AdjacencyIntMap (AdjacencyIntMap)
import "algebraic-graphs" Algebra.Graph.AdjacencyIntMap qualified as AdjacencyIntMap
import "algebraic-graphs" Algebra.Graph.AdjacencyMap qualified as AdjacencyMap
import "algebraic-graphs" Algebra.Graph.AdjacencyMap qualified as Unlabeled
  ( AdjacencyMap,
  )
import "algebraic-graphs" Algebra.Graph.Example.Todo (Todo)
import "algebraic-graphs" Algebra.Graph.Label (Dioid)
import "algebraic-graphs" Algebra.Graph.Labelled qualified as Labeled (Graph)
import "algebraic-graphs" Algebra.Graph.Labelled qualified as LabeledGraph
import "algebraic-graphs" Algebra.Graph.Labelled.AdjacencyMap qualified as Labeled
  ( AdjacencyMap,
  )
import "algebraic-graphs" Algebra.Graph.Labelled.AdjacencyMap qualified as LabeledAdjacencyMap
import "algebraic-graphs" Algebra.Graph.Relation (Relation)
import "algebraic-graphs" Algebra.Graph.Relation qualified as Relation
import "algebraic-graphs" Algebra.Graph.Relation.Preorder (PreorderRelation)
import "algebraic-graphs" Algebra.Graph.Relation.Reflexive (ReflexiveRelation)
import "algebraic-graphs" Algebra.Graph.Relation.Symmetric qualified as Symmetric
import "algebraic-graphs" Algebra.Graph.Relation.Transitive (TransitiveRelation)
import safe "base" Data.Eq (Eq)
import safe "base" Data.Function (flip)
import safe "base" Data.Monoid (Monoid, mempty)
import safe "base" Data.Ord (Ord)
import safe "base" Data.Semigroup
  ( Semigroup,
    stimes,
    stimesIdempotentMonoid,
    stimesMonoid,
    (<>),
  )
import safe "duoids" Data.Duoid (LaxOrd, Par, Seq)
import safe "duoids" Data.Duoid qualified as Duoid (Normal)
import safe "duoids" Data.Semigroup.Green qualified as Green
import safe "duoids" Data.Semigroup.Higman qualified as Higman
import safe "this" Algebra.Graph.Duoid
  ( parEmptyGraph,
    parGraph,
    seqEmptyGraph,
    seqGraph,
  )

-- adjacency int map

-- |
--
-- @since 0.0.1
instance Semigroup (Par AdjacencyIntMap) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance Monoid (Par AdjacencyIntMap) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance Semigroup (Seq AdjacencyIntMap) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance Monoid (Seq AdjacencyIntMap) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance Duoid.Normal AdjacencyIntMap

-- | The subgraph order.
--
-- @since 99999
instance LaxOrd AdjacencyIntMap

-- | The subgraph order, since `Algebra.Graph.Class.overlay` is idempotent and
--   commutative.
--
-- @since 99999
instance Higman.PreOrd AdjacencyIntMap where
  divides = AdjacencyIntMap.isSubgraphOf

-- | The reversed subgraph order: since `Algebra.Graph.Class.overlay` is
--   idempotent and commutative, a graph’s factors are its subgraphs.
--
-- @since 99999
instance Green.IdealOrd AdjacencyIntMap where
  hasFactor = flip AdjacencyIntMap.isSubgraphOf

-- unlabeled adjacency map

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Par (Unlabeled.AdjacencyMap a)) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Par (Unlabeled.AdjacencyMap a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Seq (Unlabeled.AdjacencyMap a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Seq (Unlabeled.AdjacencyMap a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Duoid.Normal (Unlabeled.AdjacencyMap a)

-- | The subgraph order.
--
-- @since 99999
instance (Ord a) => LaxOrd (Unlabeled.AdjacencyMap a)

-- | The subgraph order, since `Algebra.Graph.Class.overlay` is idempotent and
--   commutative.
--
-- @since 99999
instance (Ord a) => Higman.PreOrd (Unlabeled.AdjacencyMap a) where
  divides = AdjacencyMap.isSubgraphOf

-- | The reversed subgraph order: since `Algebra.Graph.Class.overlay` is
--   idempotent and commutative, a graph’s factors are its subgraphs.
--
-- @since 99999
instance (Ord a) => Green.IdealOrd (Unlabeled.AdjacencyMap a) where
  hasFactor = flip AdjacencyMap.isSubgraphOf

-- relation

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Par (Relation a)) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Par (Relation a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Seq (Relation a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Seq (Relation a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Duoid.Normal (Relation a)

-- | The subgraph order.
--
-- @since 99999
instance (Ord a) => LaxOrd (Relation a)

-- | The subgraph order, since `Algebra.Graph.Class.overlay` is idempotent and
--   commutative.
--
-- @since 99999
instance (Ord a) => Higman.PreOrd (Relation a) where
  divides = Relation.isSubgraphOf

-- | The reversed subgraph order: since `Algebra.Graph.Class.overlay` is
--   idempotent and commutative, a graph’s factors are its subgraphs.
--
-- @since 99999
instance (Ord a) => Green.IdealOrd (Relation a) where
  hasFactor = flip Relation.isSubgraphOf

-- symmetric relation

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Par (Symmetric.Relation a)) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Par (Symmetric.Relation a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Seq (Symmetric.Relation a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Seq (Symmetric.Relation a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Duoid.Normal (Symmetric.Relation a)

-- | The subgraph order.
--
-- @since 99999
instance (Ord a) => LaxOrd (Symmetric.Relation a)

-- | The subgraph order, since `Algebra.Graph.Class.overlay` is idempotent and
--   commutative.
--
-- @since 99999
instance (Ord a) => Higman.PreOrd (Symmetric.Relation a) where
  divides = Symmetric.isSubgraphOf

-- | The reversed subgraph order: since `Algebra.Graph.Class.overlay` is
--   idempotent and commutative, a graph’s factors are its subgraphs.
--
-- @since 99999
instance (Ord a) => Green.IdealOrd (Symmetric.Relation a) where
  hasFactor = flip Symmetric.isSubgraphOf

-- unlabeled graph

-- |
--
-- @since 0.0.1
instance Semigroup (Par (Unlabeled.Graph a)) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance Monoid (Par (Unlabeled.Graph a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance Semigroup (Seq (Unlabeled.Graph a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance Monoid (Seq (Unlabeled.Graph a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance Duoid.Normal (Unlabeled.Graph a)

-- | The subgraph order.
--
-- @since 99999
instance (Ord a) => LaxOrd (Unlabeled.Graph a)

-- | The subgraph order, since `Algebra.Graph.Class.overlay` is idempotent and
--   commutative.
--
-- @since 99999
instance (Ord a) => Higman.PreOrd (Unlabeled.Graph a) where
  divides = Graph.isSubgraphOf

-- | The reversed subgraph order: since `Algebra.Graph.Class.overlay` is
--   idempotent and commutative, a graph’s factors are its subgraphs.
--
-- @since 99999
instance (Ord a) => Green.IdealOrd (Unlabeled.Graph a) where
  hasFactor = flip Graph.isSubgraphOf

-- transitive relation

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Par (TransitiveRelation a)) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Par (TransitiveRelation a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Seq (TransitiveRelation a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Seq (TransitiveRelation a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Duoid.Normal (TransitiveRelation a)

-- | The subgraph order.
--
-- @since 99999
instance (Ord a) => LaxOrd (TransitiveRelation a)

-- reflexive relation

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Par (ReflexiveRelation a)) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Par (ReflexiveRelation a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Seq (ReflexiveRelation a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Seq (ReflexiveRelation a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Duoid.Normal (ReflexiveRelation a)

-- | The subgraph order.
--
-- @since 99999
instance (Ord a) => LaxOrd (ReflexiveRelation a)

-- preorder relation

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Par (PreorderRelation a)) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Par (PreorderRelation a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Seq (PreorderRelation a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Seq (PreorderRelation a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Duoid.Normal (PreorderRelation a)

-- | The subgraph order.
--
-- @since 99999
instance (Ord a) => LaxOrd (PreorderRelation a)

-- todo

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Par (Todo a)) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Par (Todo a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Semigroup (Seq (Todo a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Ord a) => Monoid (Seq (Todo a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance (Ord a) => Duoid.Normal (Todo a)

-- | The subgraph order.
--
-- @since 99999
instance (Ord a) => LaxOrd (Todo a)

-- labeled adjacency map

-- |
--
-- @since 0.0.1
instance
  (Dioid e, Eq e, Ord a) =>
  Semigroup (Par (Labeled.AdjacencyMap e a))
  where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance (Dioid e, Eq e, Ord a) => Monoid (Par (Labeled.AdjacencyMap e a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance (Dioid e, Eq e, Ord a) => Semigroup (Seq (Labeled.AdjacencyMap e a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Dioid e, Eq e, Ord a) => Monoid (Seq (Labeled.AdjacencyMap e a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance (Dioid e, Eq e, Ord a) => Duoid.Normal (Labeled.AdjacencyMap e a)

-- | The subgraph order.
--
-- @since 99999
instance (Dioid e, Eq e, Ord a) => LaxOrd (Labeled.AdjacencyMap e a)

-- | The subgraph order, since `Algebra.Graph.Class.overlay` is idempotent and
--   commutative.
--
-- @since 99999
instance
  (Dioid e, Eq e, Ord a) =>
  Higman.PreOrd (Labeled.AdjacencyMap e a)
  where
  divides = LabeledAdjacencyMap.isSubgraphOf

-- | The reversed subgraph order: since `Algebra.Graph.Class.overlay` is
--   idempotent and commutative, a graph’s factors are its subgraphs.
--
-- @since 99999
instance
  (Dioid e, Eq e, Ord a) =>
  Green.IdealOrd (Labeled.AdjacencyMap e a)
  where
  hasFactor = flip LabeledAdjacencyMap.isSubgraphOf

-- labeled graph

-- |
--
-- @since 0.0.1
instance (Dioid e) => Semigroup (Par (Labeled.Graph e a)) where
  (<>) = parGraph
  stimes = stimesIdempotentMonoid

-- |
--
-- @since 0.0.1
instance (Dioid e) => Monoid (Par (Labeled.Graph e a)) where
  mempty = parEmptyGraph

-- |
--
-- @since 0.0.1
instance (Dioid e) => Semigroup (Seq (Labeled.Graph e a)) where
  (<>) = seqGraph
  stimes = stimesMonoid

-- |
--
-- @since 0.0.1
instance (Dioid e) => Monoid (Seq (Labeled.Graph e a)) where
  mempty = seqEmptyGraph

-- |
--
-- @since 0.0.1
instance (Dioid e) => Duoid.Normal (Labeled.Graph e a)

-- | The subgraph order.
--
-- @since 99999
instance (Dioid e, Eq e, Ord a) => LaxOrd (Labeled.Graph e a)

-- | The subgraph order, since `Algebra.Graph.Class.overlay` is idempotent and
--   commutative.
--
-- @since 99999
instance (Dioid e, Eq e, Ord a) => Higman.PreOrd (Labeled.Graph e a) where
  divides = LabeledGraph.isSubgraphOf

-- | The reversed subgraph order: since `Algebra.Graph.Class.overlay` is
--   idempotent and commutative, a graph’s factors are its subgraphs.
--
-- @since 99999
instance (Dioid e, Eq e, Ord a) => Green.IdealOrd (Labeled.Graph e a) where
  hasFactor = flip LabeledGraph.isSubgraphOf
