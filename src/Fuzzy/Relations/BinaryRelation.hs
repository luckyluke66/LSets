{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

-- | Finite fuzzy relations whose source and target can have different types.
module Fuzzy.Relations.BinaryRelation (
    BinaryRelation,
    fromDomains,
    sourceDomain,
    targetDomain,
    compose
) where

import Data.List (intersect, nub)
import qualified Fuzzy.Sets.LSet as Set
import FuzzySet (FuzzySet(..))
import qualified FuzzySet as SetOps
import Lattices.ResiduatedLattice (ResiduatedLattice(..), BoundedLattice(..))

-- | A relation with ordered source and target domains and bounded membership.
--
-- 'fromDomains' uses the full Cartesian product. The 'FuzzySet' constructor
-- accepts an explicit pair universe and infers both domains from those pairs.
-- Generic set operations that construct a result infer its domains the same way.
data BinaryRelation a b l = BinaryRelation
    { sourceDomain :: [a]
    , targetDomain :: [b]
    , pairSet :: Set.LSet (a, b) l
    }

instance (Eq a, Eq b, ResiduatedLattice l) => FuzzySet (BinaryRelation a b l) (a, b) l where
    mkFuzzySet degree pairs =
        BinaryRelation (nub (map fst pairs)) (nub (map snd pairs)) (Set.fromFunction degree pairs)
    member = SetOps.member . pairSet
    universe = SetOps.universe . pairSet

-- | Build a relation on the Cartesian product of the supplied domains.
-- Each domain keeps its first occurrence of every element. Both domains are
-- retained even when one is empty. Membership outside the product is 'bot'.
fromDomains
    :: (Eq a, Eq b, ResiduatedLattice l)
    => [a] -> [b] -> ((a, b) -> l) -> BinaryRelation a b l
fromDomains sources targets degree = BinaryRelation source target pairs
    where
        source = nub sources
        target = nub targets
        pairs = Set.fromFunction degree [(x, y) | x <- source, y <- target]

-- | Compose two relations in path order, from @a@ through @b@ to @c@.
-- For each output pair, take the lattice join of the t-norms along all paths
-- through elements shared by the two middle domains. With no shared elements,
-- every output pair has degree 'bot'. The result keeps the outer domains.
compose
    :: (Eq a, Eq b, Eq c, ResiduatedLattice l)
    => BinaryRelation a b l -> BinaryRelation b c l -> BinaryRelation a c l
compose left right = fromDomains (sourceDomain left) (targetDomain right) degree
    where
        middle = targetDomain left `intersect` sourceDomain right
        degree (x, z) = foldr (\/) bot
            [member left (x, y) `tnorm` member right (y, z) | y <- middle]
