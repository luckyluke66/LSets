module Fuzzy.Relations.BinaryRelationTest (binaryRelationTests) where

import Fuzzy.Relations (BinaryRelation, compose, fromDomains, sourceDomain, targetDomain)
import FuzzySet (alphaCut, member, mkFuzzySet, union, universe)
import Lattices.UnitIntervalStructures.Godel (UIGodel)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

data Patient = Ada | Bo deriving (Eq, Show)
data Symptom = Fever | Cough | Rash deriving (Eq, Show)
data Diagnosis = Flu deriving (Eq, Show)

patientSymptoms :: BinaryRelation Patient Symptom UIGodel
patientSymptoms = fromDomains [Ada, Bo, Ada] [Fever, Cough, Cough] degree
    where
        degree (Ada, Fever) = 0.9
        degree (Ada, Cough) = 0.6
        degree _ = 0

binaryRelationTests :: TestTree
binaryRelationTests = testGroup "BinaryRelation"
    [ testCase "domain construction and generic set operations" $ do
        sourceDomain patientSymptoms @?= [Ada, Bo]
        targetDomain patientSymptoms @?= [Fever, Cough]
        member patientSymptoms (Ada, Rash) @?= 0
        let reported = mkFuzzySet (const 1) [(Bo, Rash), (Ada, Fever)]
        universe reported @?= [(Bo, Rash), (Ada, Fever)]
        member reported (Bo, Fever) @?= 0
        alphaCut 0.8 (union patientSymptoms reported) @?= [(Ada, Fever), (Bo, Rash)]
    , testCase "composition joins paths through the shared middle domain" $ do
        let symptomDiagnoses = fromDomains [Rash, Cough, Fever] [Flu] $ \(symptom, _) ->
                if symptom == Fever then 0.4 else 0.8
            result = compose patientSymptoms symptomDiagnoses
        sourceDomain result @?= [Ada, Bo]
        targetDomain result @?= [Flu]
        member result (Ada, Flu) @?= 0.6
        member result (Bo, Flu) @?= 0
    , testCase "composition keeps outer domains when a middle domain is empty" $ do
        let left = fromDomains [Ada] [] (const 1) :: BinaryRelation Patient Symptom UIGodel
            right = fromDomains [Fever] [Flu] (const 1)
            result = compose left right
        universe left @?= []
        sourceDomain left @?= [Ada]
        universe result @?= [(Ada, Flu)]
        member result (Ada, Flu) @?= 0
    ]
