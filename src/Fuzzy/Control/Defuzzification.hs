-- | Defuzzification operators for fuzzy sets over numeric universes.
module Fuzzy.Control.Defuzzification (
    centerOfGravity,
    centerOfGravityMod,
    centerOfMaxima,
    meanOfMaxima,
    maxMembership
) where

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
centerOfMaxima set = case maximaValues set of
    [] -> 0
    maxima -> (maximum maxima + minimum maxima) / 2

-- | Average the universe elements with maximal membership.
-- Returns 0 for an empty universe.
meanOfMaxima :: ResiduatedLattice l => LSet Double l -> Double
meanOfMaxima set = case maximaValues set of
    [] -> 0
    maxima -> sum maxima / fromIntegral (length maxima)

maximaValues :: ResiduatedLattice l => LSet Double l -> [Double]
maximaValues set = [x | (x, degree) <- pairs, degree == peak]
    where
        pairs = toList set
        peak = maximum (map snd pairs)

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
