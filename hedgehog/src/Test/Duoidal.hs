{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE Trustworthy #-}

-- |
-- Copyright: 2024 Greg Pfeil
-- License: AGPL-3.0-only WITH Universal-FOSS-exception-1.0 OR LicenseRef-proprietary
module Test.Duoidal
  ( validate,
    validateWith,
    validateSequential,
    validateNormal,
    validateNormalWith,
    validateEmbedding,
    validateCommutative,
    validateHomomorphism,
  )
where

import safe "base" Control.Applicative ((<*>))
import safe "base" Control.Applicative qualified as Base (pure)
import safe "base" Control.Category (id, (.))
import safe "base" Control.Monad ((=<<))
import safe "base" Data.Bool (Bool (True), not, (&&), (||))
import safe "base" Data.Eq (Eq, (==))
import safe "base" Data.Foldable (elem)
import safe "base" Data.Function (($))
import safe "base" Data.Functor (fmap, (<$>))
import safe "base" Data.Proxy (Proxy (Proxy))
import safe "base" Data.Semigroup ((<>))
import safe "base" Data.String (String)
import safe "base" Data.Tuple (fst, snd, swap, uncurry)
import safe "base" Data.Typeable (Typeable, showsTypeRep, typeRep)
import safe "base" System.IO (IO)
import safe "base" Text.Show (Show)
import safe "duoids" Control.Duoidal
  ( Duoidal,
    LaxOrd1,
    join,
    liftA2,
    liftLaxLE,
    liftM2,
    pure,
    return,
    (>>=),
  )
import safe "duoids" Control.Duoidal qualified as Duoidal (Normal)
import safe "duoids" Control.Duoidal.Laws
  ( interchange,
    joinUnit,
    splitUnit,
    swapUnit,
    unswapUnit,
  )
import safe "duoids" Data.Duoid.Laws (Law (Law), checkLaw)
import "hedgehog" Hedgehog qualified
import "hedgehog" Hedgehog.Gen qualified as Gen
import "hedgehog" Hedgehog.Internal.Property qualified as Hedgehog
  ( GroupName (GroupName),
  )
import "hedgehog" Hedgehog.Range qualified as Range

showType :: (Typeable a) => proxy a -> String
showType a =
  let typeStr = showsTypeRep (typeRep a) ""
   in if ' ' `elem` typeStr
        then "(" <> typeStr <> ")"
        else typeStr

-- | `Control.Duoidal.Sequential`’s `Control.Applicative.Applicative` agrees
--   with its `Control.Monad.Monad`, as [`Control.Monad.Monad`’s
--   laws](https://hackage.haskell.org/package/base/docs/Control-Monad.html#t:Monad)
--   require: “@(\<*\>) = ap@”.
apBind :: (Duoidal f, Eq (f (a, b))) => Law (f a, f b) (f (a, b))
apBind =
  Law (==) (uncurry (liftM2 (,))) \(fa, fb) ->
    fa >>= \a -> fb >>= \b -> return (a, b)

parallelProperties ::
  ( Duoidal f,
    forall x. (Eq x) => Eq (f x),
    forall x. (Show x) => Show (f x)
  ) =>
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  [(Hedgehog.PropertyName, Hedgehog.Property)]
parallelProperties genF =
  let genFInt = genF $ Gen.int32 Range.linearBounded
   in [ ( "Parallel associativity",
          propertyFromLaw
            ( Law
                (==)
                ( \(fa, fb, fc) ->
                    fmap (\(a, (b, c)) -> ((a, b), c))
                      . liftA2 (,) fa
                      $ liftA2 (,) fb fc
                )
                \(fa, fb, fc) -> liftA2 (,) (liftA2 (,) fa fb) fc
            )
            $ (,,) <$> genFInt <*> genFInt <*> genFInt
        ),
        ( "Parallel left identity",
          propertyFromLaw
            (Law (==) (fmap snd . liftA2 (,) (pure ())) id)
            genFInt
        ),
        ( "Parallel right identity",
          propertyFromLaw
            (Law (==) (\fa -> fst <$> liftA2 (,) fa (pure ())) id)
            genFInt
        )
      ]
-- Fixing this lint would make each side of a law the same expression.
{-# ANN parallelProperties ("HLint: ignore Use fmap" :: String) #-}
{-# INLINEABLE parallelProperties #-}

sequentialProperties ::
  ( Duoidal f,
    forall x. (Eq x) => Eq (f x),
    forall x. (Show x) => Show (f x)
  ) =>
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  [(Hedgehog.PropertyName, Hedgehog.Property)]
sequentialProperties genF =
  let genFInt = genF $ Gen.int32 Range.linearBounded
   in [ ( "Sequential associativity",
          propertyFromLaw (Law (==) (join . join) (join . fmap join))
            . genF
            $ genF genFInt
        ),
        ( "Sequential left identity",
          propertyFromLaw (Law (==) (join . return) id) genFInt
        ),
        ( "Sequential right identity",
          propertyFromLaw (Law (==) (join . fmap return) id) genFInt
        ),
        ("apBind", propertyFromLaw apBind $ (,) <$> genFInt <*> genFInt)
      ]
-- Fixing this lint would make each side of a law the same expression.
{-# ANN sequentialProperties ("HLint: ignore Use =<<" :: String) #-}
{-# INLINEABLE sequentialProperties #-}

propertyFromLaw :: (Show a) => Law a b -> Hedgehog.Gen a -> Hedgehog.Property
propertyFromLaw law genA =
  Hedgehog.property $ Hedgehog.assert . checkLaw law =<< Hedgehog.forAll genA
{-# INLINEABLE propertyFromLaw #-}

nonNormalProperties ::
  forall f.
  ( Duoidal f,
    forall x. (Eq x) => Eq (f x),
    forall x. (Show x) => Show (f x)
  ) =>
  (forall x. (Eq x) => f x -> f x -> Bool) ->
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  [(Hedgehog.PropertyName, Hedgehog.Property)]
nonNormalProperties rel genF =
  let genInt = Gen.int32 Range.linearBounded
      genFInt = genF genInt
   in parallelProperties genF
        <> sequentialProperties genF
        <> [ ( "interchange",
               propertyFromLaw (interchange rel) $
                 (,,,) <$> genFInt <*> genFInt <*> genFInt <*> genFInt
             ),
             ("splitUnit", propertyFromLaw (splitUnit rel) genInt),
             ("joinUnit", propertyFromLaw (joinUnit rel) genInt),
             ("swapUnit", propertyFromLaw (swapUnit rel) genInt)
           ]
{-# INLINEABLE nonNormalProperties #-}

-- | The two sides of interchange.
interchanged ::
  (Duoidal f, Show x, forall y. (Show y) => Show (f y)) =>
  (forall y. Hedgehog.Gen y -> Hedgehog.Gen (f y)) ->
  Hedgehog.Gen x ->
  Hedgehog.PropertyT IO (f ((x, x), (x, x)), f ((x, x), (x, x)))
interchanged genF genX = do
  fa <- Hedgehog.forAll $ genF genX
  fb <- Hedgehog.forAll $ genF genX
  fc <- Hedgehog.forAll $ genF genX
  fd <- Hedgehog.forAll $ genF genX
  let Law _ lhs rhs = interchange (\_ _ -> True)
  Base.pure (lhs (fa, fb, fc, fd), rhs (fa, fb, fc, fd))
{-# INLINEABLE interchanged #-}

-- | The `LaxOrd1` laws, at @(`Data.Eq.==`)@ on `Bool`. The inputs come from
--   interchange, so they hold consistently. Except for transitivity’s: chains
--   don’t come from interchange, so those are drawn at random, over more tests,
--   and must hold at least 1% of the time.
laxOrd1Properties ::
  forall f.
  (LaxOrd1 f, forall x. (Show x) => Show (f x)) =>
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  [(Hedgehog.PropertyName, Hedgehog.Property)]
laxOrd1Properties genF =
  let genFBool = genF Gen.bool
      le :: forall x. (Eq x) => f x -> f x -> Bool
      le = liftLaxLE (==)
      first :: ((x, x), (x, x)) -> x
      first = fst . fst
   in [ ( "LaxOrd1 reflexivity",
          Hedgehog.property $
            Hedgehog.assert . (\fa -> le fa fa) =<< Hedgehog.forAll genFBool
        ),
        ( "LaxOrd1 transitivity",
          Hedgehog.withTests 1000 $ Hedgehog.property do
            fa <- Hedgehog.forAll genFBool
            fb <- Hedgehog.forAll genFBool
            fc <- Hedgehog.forAll genFBool
            Hedgehog.cover 1 "premises hold" $ le fa fb && le fb fc
            Hedgehog.assert $ not (le fa fb && le fb fc) || le fa fc
        ),
        ( "LaxOrd1 naturality",
          Hedgehog.property do
            (x, y) <- interchanged genF Gen.bool
            Hedgehog.assert $
              not (le x y) || le (fmap first x) (fmap first y)
        ),
        ( "Parallel monotonicity",
          Hedgehog.property do
            (fa, fa') <- interchanged genF Gen.bool
            (fb, fb') <- interchanged genF Gen.bool
            Hedgehog.assert $
              not (le fa fa' && le fb fb')
                || le (liftA2 (,) fa fb) (liftA2 (,) fa' fb')
        ),
        ( "Sequential monotonicity",
          Hedgehog.property do
            (x, y) <- interchanged genF genFBool
            let ffa = fmap first x
                ffa' = fmap first y
            Hedgehog.assert $
              not (liftLaxLE le ffa ffa') || le (join ffa) (join ffa')
        )
      ]
{-# INLINEABLE laxOrd1Properties #-}

withProperties ::
  [(Hedgehog.PropertyName, Hedgehog.Property)] ->
  Hedgehog.Group ->
  Hedgehog.Group
withProperties props (Hedgehog.Group name props') =
  Hedgehog.Group name $ props' <> props

-- | A property group that checks the `Duoidal` laws for a functor, up to its
--   `LaxOrd1`, and the `LaxOrd1` laws.
--
-- @since 0.0.1
validate ::
  forall f.
  ( LaxOrd1 f,
    forall x. (Eq x) => Eq (f x),
    forall x. (Show x) => Show (f x),
    Typeable f
  ) =>
  -- | generator
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  Hedgehog.Group
validate genF =
  withProperties (laxOrd1Properties genF) $ validateWith (liftLaxLE (==)) genF
{-# INLINEABLE validate #-}

-- | `validate` up to a given order, for a functor without a `LaxOrd1`. It
--   doesn’t check the order’s own laws, which need more than the relation.
--
-- @since 99999
validateWith ::
  forall f.
  ( Duoidal f,
    forall x. (Eq x) => Eq (f x),
    forall x. (Show x) => Show (f x),
    Typeable f
  ) =>
  -- | relation
  (forall x. (Eq x) => f x -> f x -> Bool) ->
  -- | generator
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  Hedgehog.Group
validateWith rel genF =
  Hedgehog.Group
    (Hedgehog.GroupName $ "Duoidal " <> showType (Proxy :: Proxy f))
    $ nonNormalProperties rel genF
{-# INLINEABLE validateWith #-}

-- | A property group that checks that a functor’s `Control.Duoidal.Sequential`
--   is a lawful `Control.Monad.Monad`, agreeing with its
--   `Control.Applicative.Applicative`. These are some of the properties
--   `validate` checks, for a functor that doesn’t satisfy the others, or whose
--   arguments to `validate` are hard to write.
--
-- @since 99999
validateSequential ::
  forall f.
  ( Duoidal f,
    forall x. (Eq x) => Eq (f x),
    forall x. (Show x) => Show (f x),
    Typeable f
  ) =>
  -- | generator
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  Hedgehog.Group
validateSequential genF =
  Hedgehog.Group
    (Hedgehog.GroupName $ "Sequential " <> showType (Proxy :: Proxy f))
    $ sequentialProperties genF

-- | A property group that checks the `Duoidal.Normal` laws for a functor, up
--   to its `LaxOrd1`, and the `LaxOrd1` laws.
--
-- @since 99999
validateNormal ::
  forall f.
  ( Duoidal.Normal f,
    LaxOrd1 f,
    forall x. (Eq x) => Eq (f x),
    forall x. (Show x) => Show (f x),
    Typeable f
  ) =>
  -- | generator
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  Hedgehog.Group
validateNormal genF =
  withProperties (laxOrd1Properties genF) $
    validateNormalWith (liftLaxLE (==)) genF
{-# INLINEABLE validateNormal #-}

-- | `validateNormal` up to a given order, for a functor without a `LaxOrd1`. It
--   doesn’t check the order’s own laws, which need more than the relation.
--
-- @since 99999
validateNormalWith ::
  forall f.
  ( Duoidal.Normal f,
    forall x. (Eq x) => Eq (f x),
    forall x. (Show x) => Show (f x),
    Typeable f
  ) =>
  -- | relation
  (forall x. (Eq x) => f x -> f x -> Bool) ->
  -- | generator
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  Hedgehog.Group
validateNormalWith rel genF =
  Hedgehog.Group
    (Hedgehog.GroupName $ "Duoidal.Normal " <> showType (Proxy :: Proxy f))
    $ ( "unswapUnit",
        propertyFromLaw (unswapUnit rel) $ Gen.int32 Range.linearBounded
      )
      : nonNormalProperties rel genF
{-# INLINEABLE validateNormalWith #-}

-- | A property group that checks that a natural transformation, such as
--   `Control.Duoidal.Trans.Class.lift`, is an order embedding: it relates two
--   actions exactly when the source does. Some pairs come from interchange, so
--   that they’re related, and others at random.
--
-- @since 99999
validateEmbedding ::
  forall m n.
  ( LaxOrd1 m,
    LaxOrd1 n,
    forall x. (Show x) => Show (m x),
    Typeable m,
    Typeable n
  ) =>
  -- | embedding
  (forall x. m x -> n x) ->
  -- | generator
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (m x)) ->
  Hedgehog.Group
validateEmbedding embed genM =
  let reflected :: (Eq x) => m x -> m x -> Bool
      reflected x y = liftLaxLE (==) x y == liftLaxLE (==) (embed x) (embed y)
   in Hedgehog.Group
        ( Hedgehog.GroupName $
            "Embedding "
              <> showType (Proxy :: Proxy m)
              <> " → "
              <> showType (Proxy :: Proxy n)
        )
        [ ( "order embedding (interchanged pairs)",
            Hedgehog.property $
              Hedgehog.assert . uncurry reflected
                =<< interchanged genM Gen.bool
          ),
          ( "order embedding (random pairs)",
            Hedgehog.property do
              x <- Hedgehog.forAll $ genM Gen.bool
              y <- Hedgehog.forAll $ genM Gen.bool
              Hedgehog.assert $ reflected x y
          )
        ]
{-# INLINEABLE validateEmbedding #-}

-- | A property group that checks that a functor’s `Control.Duoidal.Sequential`
--   is commutative: running two actions in either order gives the same result.
--   The `Control.Duoidal.Duoidal` laws can’t tell this, since they also hold
--   for non-commutative monads.
--
-- @since 99999
validateCommutative ::
  forall f.
  ( Duoidal f,
    forall x. (Eq x) => Eq (f x),
    forall x. (Show x) => Show (f x),
    Typeable f
  ) =>
  -- | generator
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (f x)) ->
  Hedgehog.Group
validateCommutative genF =
  let genFInt = genF $ Gen.int32 Range.linearBounded
   in Hedgehog.Group
        (Hedgehog.GroupName $ "Commutative " <> showType (Proxy :: Proxy f))
        [ ( "commutativity",
            propertyFromLaw
              ( Law
                  (==)
                  (uncurry (liftM2 (,)))
                  \(fa, fb) -> swap <$> liftM2 (,) fb fa
              )
              $ (,) <$> genFInt <*> genFInt
          )
        ]
{-# INLINEABLE validateCommutative #-}

-- | A property group that checks that a natural transformation is a
--   homomorphism of duoidal functors: it preserves both units and both
--   products.
--
-- @since 99999
validateHomomorphism ::
  forall m n.
  ( Duoidal m,
    Duoidal n,
    forall x. (Eq x) => Eq (n x),
    forall x. (Show x) => Show (m x),
    Typeable m,
    Typeable n
  ) =>
  -- | homomorphism
  (forall x. m x -> n x) ->
  -- | generator
  (forall x. Hedgehog.Gen x -> Hedgehog.Gen (m x)) ->
  Hedgehog.Group
validateHomomorphism hom genM =
  let genInt = Gen.int32 Range.linearBounded
      genMInt = genM genInt
   in Hedgehog.Group
        ( Hedgehog.GroupName $
            "Homomorphism "
              <> showType (Proxy :: Proxy m)
              <> " → "
              <> showType (Proxy :: Proxy n)
        )
        [ ( "Parallel unit",
            propertyFromLaw (Law (==) (hom . pure) pure) genInt
          ),
          ( "Sequential unit",
            propertyFromLaw (Law (==) (hom . return) return) genInt
          ),
          ( "Parallel product",
            propertyFromLaw
              ( Law
                  (==)
                  (hom . uncurry (liftA2 (,)))
                  \(ma, mb) -> liftA2 (,) (hom ma) (hom mb)
              )
              $ (,) <$> genMInt <*> genMInt
          ),
          ( "Sequential product",
            propertyFromLaw
              ( Law
                  (==)
                  (hom . uncurry (liftM2 (,)))
                  \(ma, mb) -> liftM2 (,) (hom ma) (hom mb)
              )
              $ (,) <$> genMInt <*> genMInt
          )
        ]
{-# INLINEABLE validateHomomorphism #-}
