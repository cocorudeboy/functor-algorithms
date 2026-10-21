{-# LANGUAGE DeriveFunctor #-}

module Poison.Algorithms.DynamicProgramming where

import Poison.Algorithms.ATreeFMap
import Poison.Algorithms.Memo

import Poison.DataStructures.ATreeF
import Poison.DataStructures.Fix
import Poison.DataStructures.LeafBTreeF
import Poison.DataStructures.ListF
import Poison.DataStructures.RedBlackTreeF

{-
                  #  Homework - Dynamic Programming
#
#  Problem:   Lattice Paths (Dynamic Programming Approach)
#
#  Prompt:    Count the number of unique paths to travel from the top left
#             to the bottom right of a lattice of squares.
#
#  Input:     An interger N (which is the size of the lattice)
#  Output:    An interger (which represents the number of unique paths)
#
#  Example:   input: 2
#
#             (2 x 2 lattice of squares)
#              __ __
#             |__|__|
#             |__|__|
#
#             output: 6 (number of unique paths from top left corner to bottom
#                     right)
#
#  Notes:     What is the time and auxilliary space complexity of your solution?
#
#             When moving through the lattice, you can only move either down or
#             to the right.
#
#             You did this problem before with recursion. Try implementing it
#             now with dynamic programming!
# I wonder if there is a way to memoize ana and cata directly
-}

latticePaths m n = cata countPathsAlg (ana buildLatticeCoAlg (m, n))

latticePathsMemoHylo m n = memoHylo buildLatticeCoAlg countPathsAlg (m, n)

-- recursive solution without dynamic programming
buildLatticeCoAlg :: (Int, Int) -> LeafBTreeF Int (Int, Int)
buildLatticeCoAlg (m, n) 
        | m == 0 && n == 0 = LeafBTreeLeafF 1
        | m < 0 || n < 0 = LeafBTreeLeafF 0
        | otherwise = LeafBTreeNodeF (m - 1, n) (m, n - 1)

countPathsAlg :: LeafBTreeF Int Int -> Int
countPathsAlg (LeafBTreeLeafF n) = n
countPathsAlg (LeafBTreeNodeF a b) = a + b


buildLPRCoAlg :: RCoalgebra (LeafBTreeF Int) (Int, Int)
buildLPRCoAlg (m, n) 
        | m == 0 && n == 0 = LeafBTreeLeafF 1
        | m < 0 || n < 0 = LeafBTreeLeafF 0
        | otherwise = LeafBTreeNodeF (Right (m - 1, n)) (Right (m, n - 1))

countPathsRAlg :: RAlgebra (LeafBTreeF Int) Int
countPathsRAlg (LeafBTreeLeafF n) = n
countPathsRAlg (LeafBTreeNodeF (_, a) (_, b)) = a + b

latticePathsRMemo m n = memoParaApo buildLPRCoAlg countPathsRAlg (m, n)

{-
                  #  Problem: Coin Sum
#
#  Given an array of coins and a target total, return how many
#  unique ways there are to use the coins to make up that total.
#
#  Input:  coins {Integer Array}, total {Integer}
#  Output: {Integer}
#
#
#  Example:
#  Input:  [1,2,3], 4
#  Output: 4
#
#  1+1+1+1
#  1+3
#  1+1+2
#  2+2
#
#
#  Input:  [2,5,3,6], 10
#  Output: 5
#
#          2+3+5
#          5+5
#          2+3+2+3
#          2+2+6
#          2+2+2+2+2
#
#  Note: You have an unlimited number of each coin type. All coins in the
#        coin array will be unique
#        Order does not matter. Ex: One penny and one nickel to create six
#        cents is equivalent to one nickel and one penny
#
#


# Time Complexity:
# Auxiliary Space Complexity:
-}
data CoinSumInterim r = CoinSumLeaf Int | CoinSumBranch r r deriving (Functor, Show)

buildCoinSumPCoalg :: RCoalgebra CoinSumInterim (Int, ListF' Int)
buildCoinSumPCoalg (target, In NilF)
        | target == 0 = CoinSumLeaf 1
        | otherwise = CoinSumLeaf 0
buildCoinSumPCoalg (target, In (ConsF a as))
        | target == 0 = CoinSumLeaf 1
        | target < 0 = CoinSumLeaf 0
        | otherwise = 
                CoinSumBranch 
                (Right (target, as)) 
                (Right (target - a, In (ConsF a as)))

coinSumAlg :: RAlgebra CoinSumInterim Int 
coinSumAlg (CoinSumLeaf n) = n
coinSumAlg (CoinSumBranch (_, deleteCoin) (_, useCoin)) =
        deleteCoin + useCoin

coinSum target list = para coinSumAlg (apo buildCoinSumPCoalg (target, list))

coinSumMemo target list = memoParaApo buildCoinSumPCoalg coinSumAlg (target, list)
