{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

-- | Finite fuzzy relations over three potentially different types.
module Fuzzy.Relations.TernaryRelation (
    TernaryRelation,
    fromTernaryDomains,
    firstDomain,
    secondDomain,
    thirdDomain,
    projectMiddle
) where

import Data.List (nub)
import Fuzzy.Relations.BinaryRelation (BinaryRelation, fromDomains)
import qualified Fuzzy.Sets.LSet as Set
import FuzzySet (FuzzySet(..))
import Lattices.ResiduatedLattice (BoundedLattice(..), ResiduatedLattice)

-- | A fuzzy relation over triples with three ordered domains.
-- 'mkFuzzySet' and generic operations that use it infer the domains from
-- their explicit triple universe. 'fromTernaryDomains' stores all three
-- declared domains, even when their Cartesian product is empty.
data TernaryRelation a b c l = TernaryRelation
    { firstDomain :: [a]
    , secondDomain :: [b]
    , thirdDomain :: [c]
    , tripleSet :: Set.LSet (a, b, c) l
    }

instance (Eq a, Eq b, Eq c, ResiduatedLattice l) => FuzzySet (TernaryRelation a b c l) (a, b, c) l where
    mkFuzzySet degree triples = TernaryRelation
        (nub [x | (x, _, _) <- triples])
        (nub [y | (_, y, _) <- triples])
        (nub [z | (_, _, z) <- triples])
        (Set.fromFunction degree triples)
    member = Set.member . tripleSet
    universe = Set.universe . tripleSet

-- | Build a relation on the Cartesian product of three domains.
-- Each domain keeps its first occurrence of every element. Membership outside
-- the product returns 'bot'.
fromTernaryDomains
    :: (Eq a, Eq b, Eq c, ResiduatedLattice l)
    => [a] -> [b] -> [c] -> ((a, b, c) -> l) -> TernaryRelation a b c l
fromTernaryDomains xs ys zs degree = TernaryRelation first second third triples
    where
        first = nub xs
        second = nub ys
        third = nub zs
        triples = Set.fromFunction degree [(x, y, z) | x <- first, y <- second, z <- third]

-- | Eliminate the middle axis by joining membership over all its values.
-- The binary result retains the first and third domains. An empty middle
-- domain gives 'bot' at every output pair.
projectMiddle
    :: (Eq a, Eq b, Eq c, ResiduatedLattice l)
    => TernaryRelation a b c l -> BinaryRelation a c l
projectMiddle relation = fromDomains (firstDomain relation) (thirdDomain relation) degree
    where
        degree (x, z) = foldr (\/) bot
            [member relation (x, y, z) | y <- secondDomain relation]
