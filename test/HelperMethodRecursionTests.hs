module HelperMethodRecursionTests where

import Poison.Algorithms.HelperMethodRecursion
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

import Test.Tasty.HUnit (assertEqual, testCase)

        {- Id List -}
idListInput = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In NilF))))))

idListAsExpected = testCase "id list algorithm working as expected for first input" (
        assertEqual [] idListInput (idList idListInput))


        {- reverse list -}
reverseListInput = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In NilF))))))

reverseListExpected = In (ConsF 3 (In (ConsF 2 (In (ConsF 1 (In NilF))))))

reverseListAsExpected = testCase "reverse list algorithm working as expected for first input" (
        assertEqual [] reverseListExpected (reverseList reverseListInput))


        {- list pairs -}
listPairsInput = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 4 (In (ConsF 5 (In (ConsF 6 (In NilF))))))))))))

listPairsExpected = In (ConsF (In (ConsF 1 (In (ConsF 2 (In NilF))))) (In (ConsF (In (ConsF 3 (In (ConsF 4 (In NilF))))) (In (ConsF (In (ConsF 5 (In (ConsF 6 (In NilF))))) (In NilF))))))

listPairsAsExpected = testCase "list pairs algorithm working as expected for first input" (
        assertEqual [] listPairsExpected (listPairs listPairsInput))

        {- flatten -}
flattenInput = In (ConsF (In (ConsF 1 (In (ConsF 2 (In NilF))))) (In (ConsF (In (ConsF 3 (In (ConsF 4 (In NilF))))) (In (ConsF (In (ConsF 5 (In (ConsF 6 (In NilF))))) (In NilF))))))

flattenExpected = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 4 (In (ConsF 5 (In (ConsF 6 (In NilF))))))))))))

flattenAsExpected = testCase "flatten algorithm working as expected for first input" (
        assertEqual [] flattenExpected (flatten flattenInput))

        {-merge -}

mergeInput1 = In (ConsF 1 (In (ConsF 4 (In (ConsF 7 (In NilF))))))
mergeInput2 = In (ConsF 2 (In (ConsF 3 (In (ConsF 6 (In (ConsF 9 (In NilF))))))))

mergeExpected = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 4 (In (ConsF 6 (In (ConsF 7 (In (ConsF 9 (In NilF))))))))))))))

mergeAsExpected = testCase "merge algorithm working as expected for first input" (
        assertEqual [] mergeExpected (merge mergeInput1 mergeInput2))
