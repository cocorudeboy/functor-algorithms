module RBMapTests where

import Poison.Algorithms.RedBlackTreeFMap
import Poison.DataStructures.Fix
import Poison.DataStructures.RedBlackTreeF
import Test.Tasty.HUnit (assertEqual, testCase)

{-
-       y(r)
 -      / \
 -     /   \
 -   x(b)  z(b)
 -   / \   / \
 -  *   * *   *
 -
 -}

valueOfX = 1
valueOfY = 2
valueOfZ = 3

balancedRBMap :: RedBlackTreeF' (Char, Int)
balancedRBMap =
        In (RedBlackTreeNodeF Red
                (In (RedBlackTreeNodeF Black
                        (In EmptyRedBlackTreeF)
                        ('x', valueOfX)
                        (In EmptyRedBlackTreeF)))
                ('y', valueOfY)
                (In (RedBlackTreeNodeF Black
                        (In EmptyRedBlackTreeF)
                        ('z', valueOfZ)
                        (In EmptyRedBlackTreeF))))

{-
 -      y(r)
 -      / \
 -     /   \
 -   x(b)  z(b)
 -   / \   / \
 -  *   * *   *
 -   ---->
 -        y(r)
 -        / \
 -       /   \
 -     x(b)  z(b)
 -     / \   / \
 -   p(r) * *   *
 -   / \
 -  *   *
 -}

elementToInsert :: (Char, Int)
elementToInsert = ('p', 6)

expectedResultMap :: RedBlackTreeF' (Char, Int)
expectedResultMap =
        In (RedBlackTreeNodeF Red
                (In (RedBlackTreeNodeF Black
                        (In (RedBlackTreeNodeF Red
                                (In EmptyRedBlackTreeF)
                                elementToInsert
                                (In EmptyRedBlackTreeF)))
                        ('x', valueOfX)
                        (In EmptyRedBlackTreeF)))
                ('y', valueOfY)
                (In (RedBlackTreeNodeF Black
                        (In EmptyRedBlackTreeF)
                        ('z', valueOfZ)
                        (In EmptyRedBlackTreeF))))

resultMap = insertElemRBMap elementToInsert balancedRBMap

mapAsExpectedAfterInsert = testCase "insert and rebalance produces expected map" (
        assertEqual []
                expectedResultMap
                resultMap)

lookUpAfterInsert = testCase "make sure lookup function works for inserted element" (
        assertEqual []
                (Just (snd elementToInsert))
                (cata (lookUpPAlg (fst elementToInsert)) resultMap))
