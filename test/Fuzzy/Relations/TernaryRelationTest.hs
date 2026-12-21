module Fuzzy.Relations.TernaryRelationTest (ternaryRelationTests) where

import Fuzzy.Relations
    ( TernaryRelation, firstDomain, fromTernaryDomains, projectMiddle
    , secondDomain, sourceDomain, targetDomain, thirdDomain
    )
import FuzzySet (alphaCut, member, mkFuzzySet, universe)
import Lattices.UnitIntervalStructures.Godel (UIGodel)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

ternaryRelationTests :: TestTree
ternaryRelationTests = testGroup "TernaryRelation"
    [ testCase "Cartesian construction uses distinct domains and bounded membership" $ do
        let relation = fromTernaryDomains [1, 1] ['a', 'b', 'a'] [True] (const 1)
                :: TernaryRelation Int Char Bool UIGodel
        firstDomain relation @?= [1]
        secondDomain relation @?= ['a', 'b']
        thirdDomain relation @?= [True]
        alphaCut 1 relation @?= [(1, 'a', True), (1, 'b', True)]
        member relation (1, 'a', False) @?= 0
    , testCase "projection joins membership across sparse middle values" $ do
        let relation = mkFuzzySet (\(_, y, _) -> if y == 'a' then 0.3 else 0.8)
                [(1, 'a', True), (1, 'b', True), (2, 'a', False)]
                :: TernaryRelation Int Char Bool UIGodel
            projected = projectMiddle relation
        member relation (2, 'b', False) @?= 0
        sourceDomain projected @?= [1, 2]
        targetDomain projected @?= [True, False]
        member projected (1, True) @?= 0.8
        member projected (2, False) @?= 0.3
        member projected (1, False) @?= 0
    , testCase "projection preserves outer domains when the middle is empty" $ do
        let relation = fromTernaryDomains [1] [] [True] (const 1)
                :: TernaryRelation Int Char Bool UIGodel
            projected = projectMiddle relation
        universe relation @?= []
        universe projected @?= [(1, True)]
        member projected (1, True) @?= 0
    ]
