module RBSetTests where

import Poison.Algorithms.RedBlackTreeFSet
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
 -}
balancedRBTree :: RedBlackTreeF' Char
balancedRBTree =
        In (RedBlackTreeNodeF Red
                (In (RedBlackTreeNodeF Black
                        (In EmptyRedBlackTreeF)
                        'x'
                        (In EmptyRedBlackTreeF)))
                'y'
                (In (RedBlackTreeNodeF Black
                        (In EmptyRedBlackTreeF)
                        'z'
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
expectedResultTree :: RedBlackTreeF' Char
expectedResultTree =
        In (RedBlackTreeNodeF Red
                (In (RedBlackTreeNodeF Black
                        (In (RedBlackTreeNodeF Red
                                (In EmptyRedBlackTreeF)
                                'p'
                                (In EmptyRedBlackTreeF)))
                        'x'
                        (In EmptyRedBlackTreeF)))
                'y'
                (In (RedBlackTreeNodeF Black
                        (In EmptyRedBlackTreeF)
                        'z'
                        (In EmptyRedBlackTreeF))))

elementToInsert :: Char
elementToInsert = 'p'

resultTree = insertElemRBSet elementToInsert balancedRBTree

treeAsExpectedAfterInsert = testCase "insert and rebalance produces expected tree" (
                assertEqual [] 
                        expectedResultTree 
                        resultTree)

memberAfterInsert = testCase "make sure member function works for inserted element" (
                assertEqual []
                        True
                        (cata (memberPAlg elementToInsert) resultTree))
