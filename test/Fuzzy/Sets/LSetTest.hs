module Fuzzy.Sets.LSetTest (
    lsetTests
) where 

import Test.Tasty
import Test.Tasty.HUnit
import Fuzzy.Sets.LSet
import FuzzySet (UniverseMismatch(..), alphaCut, filterU, intersection, setResiduum, setResiduumChecked, setTnorm, setTnormChecked, union, universeCardinality)
import Lattices.UnitInterval
import Lattices.ResiduatedLattice
import Lattices.UnitIntervalStructures.Godel
import Fuzzy.Sets.MembershipFunctions

pairs = zip [1..10] (map mkGodelUnitInterval [0..1])


lsetTests :: TestTree
lsetTests = testGroup "LSet Tests" [
    testCase "fromList toList identity" $ assertEqual "" ((toList . fromList) pairs) pairs,
    testCase "fromList creates correct LSet" testfromList,
    testCase "fromFunction creates correct LSet" testFromFunction,
    testCase "toList converts LSet to correct list of pairs" testtoList,
    testCase "duplicate elements keep their first degree and position" $ do
        let set = fromList [(2, 0.6), (1, 0), (2, 0.9)] :: LSet Int UIGodel
        toList set @?= [(2, 0.6), (1, 0)]
        universeCardinality set @?= 2
        alphaCut 0 set @?= [2, 1],
    testCase "checked construction validates duplicates" $ do
        let build = fmap toList . (fromListChecked :: [(Int, UIGodel)] -> Either Int (LSet Int UIGodel))
        build [(2, 0.6), (1, 0), (2, 0.6)] @?= Left 2
        build [(2, 0.6), (1, 0)] @?= Right [(2, 0.6), (1, 0)],
    testCase "constructor and filtering enforce the universe on lookup" $ do
        let set = LSet (const 0.7) [2, 1, 2] :: LSet Int UIGodel
            filtered = filterU set (== 1)
            LSet degree domain = set
        domain @?= [2, 1]
        degree 3 @?= 0
        member set 3 @?= 0
        toList filtered @?= [(1, 0.7)]
        member filtered 2 @?= 0,
    testCase "mixed universes restrict each operand's contribution" $ do
        let left = fromFunction (const 0.8) [1, 2] :: LSet Int UIGodel
            right = fromFunction (const 0.3) [2, 3]
        toList (union left right) @?= [(1, 0.8), (2, 0.8), (3, 0.3)]
        toList (intersection left right) @?= [(2, 0.3)]
        toList (setResiduum left right) @?= [(1, 0), (2, 0.3)]
        toList (setTnorm left right) @?= [(1, 0), (2, 0.3)]
        fmap toList (setResiduumChecked left right) @?= Left UniverseMismatch
        fmap toList (setTnormChecked left right) @?= Left UniverseMismatch,
    testCase "checked operations accept reordered universes" $ do
        let left = fromList [(1, 0.8), (2, 0.2)] :: LSet Int UIGodel
            right = fromList [(2, 0.6), (1, 0.3)]
        fmap toList (setResiduumChecked left right) @?= Right [(1, 0.3), (2, 1)]
        fmap toList (setTnormChecked left right) @?= Right [(1, 0.3), (2, 0.2)]
    ]

testfromList :: Assertion
testfromList = do
    let pairs = [(1, 0.5), (2, 0.8)]
        lset = fromList pairs :: LSet Int UIGodel
    assertEqual "fromList membership function" (member lset 1) 0.5
    assertEqual "fromList membership function" (member lset 2) 0.8
    assertEqual "fromList universe" (universe lset) [1, 2]

testFromFunction :: Assertion
testFromFunction = do
    let f x = if x == 1 then 0.5 else 0.8
        u = [1, 2]
        lset = fromFunction f u :: LSet Int UIGodel
    assertEqual "fromFunction membership function" (member lset 1) 0.5
    assertEqual "fromFunction membership function" (member lset 2) 0.8
    assertEqual "fromFunction universe" (universe lset) [1, 2]

testtoList :: Assertion
testtoList = do
    let f x = if x == 1 then 0.5 else 0.8
        u = [1, 2]
        lset = fromFunction f u :: LSet Int UIGodel
        pairs = toList lset
    assertEqual "toList result" pairs [(1, 0.5), (2, 0.8)]
