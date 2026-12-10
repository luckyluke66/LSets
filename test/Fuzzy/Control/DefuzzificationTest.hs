module Fuzzy.Control.DefuzzificationTest (
    defuzzificationTests
) where

import Test.Tasty
import Test.Tasty.HUnit
import Fuzzy.Control.Defuzzification
import Fuzzy.Sets (LSet, alphaCutModifier, fromList, mkEmptySet)
import Lattices.UnitIntervalStructures.Godel


sampleSet :: LSet Double UIGodel
sampleSet = fromList [(1, 0.2), (2, 0.8)]


emptySet :: LSet Double UIGodel
emptySet = mkEmptySet


defuzzificationTests :: TestTree
defuzzificationTests = testGroup "Defuzzification Tests" [
    testCase "centerOfGravity on non-empty set" $
        assertEqual "centroid correct" 1.8 (centerOfGravity sampleSet),
    testCase "centerOfGravity on empty set" $
        assertEqual "empty set yields 0" 0.0 (centerOfGravity emptySet),
    testCase "centerOfMaxima uses the bounds of the maxima" $
        assertEqual "unique maximum" 2.0 (centerOfMaxima sampleSet),
    testCase "meanOfMaxima averages all peak positions" $ do
        let set = fromList [(0, 0.2), (2, 0.8), (3, 0.8), (10, 0.8)] :: LSet Double UIGodel
        meanOfMaxima set @?= 5
        centerOfMaxima set @?= 6,
    testCase "meanOfMaxima with a unique maximum" $
        meanOfMaxima sampleSet @?= 2,
    testCase "meanOfMaxima on an empty set" $
        meanOfMaxima emptySet @?= 0,
    testCase "meanMembershipMod with identity modifier" $
        assertEqual "normalized sigma count" 0.5 (meanMembershipMod id sampleSet),
    testCase "meanMembershipMod with alpha-cut modifier" $
        assertEqual "alpha-cut count over universe size" 0.5 (meanMembershipMod (alphaCutModifier 0.5) sampleSet),
    testCase "maxMembership on non-empty set" $
        assertEqual "highest membership element" 2.0 (maxMembership sampleSet),
    testCase "maxMembership on empty set" $
        assertEqual "empty set returns 0" 0.0 (maxMembership emptySet)
    ]
