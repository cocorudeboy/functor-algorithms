module DecreaseAndConquerTests where

import Poison.Algorithms.DecreaseAndConquer
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

import Test.Tasty.HUnit (assertEqual, testCase)

{- Closest Value -}
-- [1, 2, 3, 5, 5, 7, 9, 10, 11], 6 --> 5
-- [1, 2, 3], 8 --> 3
 
closestValInput1 = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 5 (In (ConsF 5 (In (ConsF 7 (In (ConsF 9 (In (ConsF 10 (In (ConsF 11 (In NilF))))))))))))))))))
closestValTarget1 = 6

closestValExpected1 = Just 5

closestValAsExpected1 = testCase "closestValue gorithm working as expected for first input" (
        assertEqual [] closestValExpected1 (closestValue closestValTarget1 closestValInput1))

closestValInput2 = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In NilF))))))
closestValTarget2 = 8

closestValExpected2 = Just 3

closestValAsExpected2 = testCase "closestValue gorithm working as expected for first input" (
        assertEqual [] closestValExpected2 (closestValue closestValTarget2 closestValInput2))
