{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Concrete fuzzy sets represented by an explicit universe and membership function.
module Fuzzy.Sets.LSet(
    LSet(LSet),
    FuzzySet(member, universe),
    fromList,
    fromListChecked,
    fromFunction,
    toList
) where

import Lattices.ResiduatedLattice
import FuzzySet
import Data.List (nub)
import Data.Maybe(fromMaybe)

-- | A fuzzy set over elements of type @a@ with truth values in lattice @l@.
--
-- The universe is finite and duplicate-free. Membership outside it is 'bot'.
data LSet a l = FiniteLSet (a -> l) ![a]

-- | Construct a set from a membership function and finite universe.
-- Matching yields the bounded membership function and deduplicated universe.
pattern LSet :: (ResiduatedLattice l, Eq a) => (a -> l) -> [a] -> LSet a l
pattern LSet f u <- FiniteLSet f u
    where LSet f u = fromFunction f u

{-# COMPLETE LSet #-}


instance (Eq a, Show a, Show l, ResiduatedLattice l) => Show (LSet a l) where
    show :: LSet a l -> String
    show set = "FuzzySet { " ++ show (toList set) ++ " }"


instance (ResiduatedLattice l, Eq a) => FuzzySet (LSet a l) a l where
    member :: LSet a l -> a -> l
    member (FiniteLSet f _) = f
    universe :: LSet a l -> [a]
    universe (FiniteLSet _ u) = u
    mkFuzzySet :: (a -> l) -> [a] -> LSet a l
    mkFuzzySet = fromFunction


-- | Build a fuzzy set from explicit @(element, membership)@ pairs.
--
-- The first occurrence of each element supplies its degree and position.
-- Elements absent from the list have degree 'bot'.
fromList :: (ResiduatedLattice l, Eq a) => [(a, l)] -> LSet a l
fromList xs = FiniteLSet f (nub (map fst xs))
    where
        f x = fromMaybe bot (lookup x xs)

-- | Build a set from explicit pairs, returning the first repeated element
-- as 'Left' if an element occurs more than once.
fromListChecked :: (ResiduatedLattice l, Eq a) => [(a, l)] -> Either a (LSet a l)
fromListChecked pairs = check [] pairs
    where
        check seen [] = Right (FiniteLSet degree (reverse seen))
        check seen ((x, _) : rest)
            | x `elem` seen = Left x
            | otherwise = check (x : seen) rest
        degree x = fromMaybe bot (lookup x pairs)


{- | Construct a fuzzy set from a membership function and a finite universe.

Repeated elements are removed in first-occurrence order. The function is
evaluated only for elements in the universe.

==== __Examples__

>>> let f x = if x == 1 then 0.8 else 0.3
>>> let set = fromFunction f [1, 2, 3] :: LSet Int UILukasiewicz
>>> toList set
[(1,0.8),(2,0.3),(3,0.3)]
-}
fromFunction :: (ResiduatedLattice l, Eq a) => (a -> l) -> [a] -> LSet a l
fromFunction f xs = FiniteLSet degree u
    where
        u = nub xs
        degree x
            | x `elem` u = f x
            | otherwise = bot


-- | Convert a fuzzy set into its explicit list representation over the stored universe.
toList :: (ResiduatedLattice l, Eq a) => LSet a l -> [(a, l)]
toList (FiniteLSet f setUniverse) = [(u, f u) | u <- setUniverse]
