module DynamicProgrammingTests where

import Poison.Algorithms.DynamicProgramming

import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

import Test.Tasty.HUnit

{- Lattice Paths -}
-- 20, 15 -> 3247943160
-- 3, 2 -> 10


latticePathsIN1 = (20, 15)
latticePathsER1 = 3247943160

latticePathsAE1 = testCase "lattice paths working as expected for first input" (
        assertEqual [] latticePathsER1 (latticePathsRMemo (fst latticePathsIN1) (snd latticePathsIN1)))

latticePathsIN2 = (3, 2)
latticePathsER2 = 10

latticePathsAE2 = testCase "lattice paths working as expected for second input" (
        assertEqual [] latticePathsER2 (latticePathsRMemo (fst latticePathsIN2) (snd latticePathsIN2)))

{- Coin Sum -}
-- [1,2,3] 4 -> 4 
-- [2,5,3,6] 10 -> 5

coinSumIN1 = (4, In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In NilF)))))))
coinSumER1 = 4

coinSumAE1 = testCase "coin sum working as expected for first input" (
        assertEqual [] coinSumER1 (coinSumMemo (fst coinSumIN1) (snd coinSumIN1)))

coinSumIN2 = (10, In (ConsF 2 (In (ConsF 5 (In (ConsF 3 (In (ConsF 6 (In NilF)))))))))
coinSumER2 = 5

coinSumAE2 = testCase "coin sum working as expected for second input" (
        assertEqual [] coinSumER2 (coinSumMemo (fst coinSumIN2) (snd coinSumIN2)))


