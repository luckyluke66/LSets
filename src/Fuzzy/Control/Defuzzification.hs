-- | Defuzzification operators for fuzzy sets over numeric universes.
module Fuzzy.Control.Defuzzification where

import Fuzzy.Sets.LSet (LSet, toList)
import Fuzzy.Sets.Cardinality
import Lattices.ResiduatedLattice (ResiduatedLattice)
import FuzzySet
import Data.List (foldl')

-- | Defuzzify a fuzzy set using the center of gravity (centroid) method.
--
-- Returns 0 for an empty universe.
centerOfGravity ::  ResiduatedLattice l => LSet Double l -> Double
centerOfGravity  = centerOfGravityMod id


-- | Defuzzify with a membership modifier function 'c'.
--
-- The modifier is applied to each membership value before computing COG.
-- Returns 0 when the modified sigma count is 0.
centerOfGravityMod :: ResiduatedLattice l => (l -> l) -> LSet Double l -> Double
centerOfGravityMod c set = if card == 0 then 0 else numer / card
    where
        pairs = toList set
        card = sigmaCountMod c set
        numer = sum [u * realToFrac (c mem) | (u, mem) <- pairs]

-- | Defuzzify by taking the midpoint of the maximum interval.
--
-- Returns the midpoint between the smallest and largest universe elements
-- with maximal membership, or 0 for an empty universe.
centerOfMaxima :: ResiduatedLattice l => LSet Double l -> Double
centerOfMaxima set
    | null pairs = 0
    | otherwise = (maximum maxima + minimum maxima) / 2
    where
        pairs = toList set
        peak = maximum (map snd pairs)
        maxima = [x | (x, degree) <- pairs, degree == peak]


-- | Mean of maxima with a modifier function.
--
-- Uses 'sigmaCountMod' for total modified membership and normalizes by universe size.
-- Returns 0 for empty universes.
meanOfMaximaMod :: ResiduatedLattice l => (l -> l) -> LSet Double l -> Double
meanOfMaximaMod c set = if sizeUniverse == 0 then 0 else card / sizeUniverse
    where
        card = sigmaCountMod c set
        sizeUniverse = fromIntegral $ universeCardinality set


-- | Return the universe element with maximal membership degree.
--
-- If multiple elements have the same maximal degree, the first encountered is returned.
-- For an empty set, returns 0.
maxMembership :: ResiduatedLattice l => LSet Double l -> Double
maxMembership set = case toList set of
    [] -> 0
    first:rest -> fst $ foldl' higher first rest
    where
        higher best candidate
            | snd candidate > snd best = candidate
            | otherwise = best
