module RBBalanceTests where

import Poison.Algorithms.RedBlackTreeFUtils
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
 -       z(b)
 -      / \
 -     /   \
 -   x(r)   *
 -   / \
 -  *    y(r)
 -      /   \
 -     *     *
 - --->
 -       y(r)
 -      / \
 -     /   \
 -   x(b)  z(b)
 -   / \   / \
 -  *   * *   *
 -}
unbalancedRBTreeLeftMiddle :: RedBlackTreeF' Char
unbalancedRBTreeLeftMiddle = 
        In (RedBlackTreeNodeF Black 
                (In (RedBlackTreeNodeF Red
                        (In EmptyRedBlackTreeF) 
                        'x' 
                        (In (RedBlackTreeNodeF Red 
                                (In EmptyRedBlackTreeF)
                                'y' 
                                (In EmptyRedBlackTreeF)))))
                'z'
                (In EmptyRedBlackTreeF))

leftMiddleBalancedAsExpected = 
        testCase "balance left middle RB tree as expected" (
                assertEqual [] 
                        balancedRBTree 
                        (cata balanceRBAlg unbalancedRBTreeLeftMiddle))

{-
 -       x(b)
 -      / \
 -     /   \
 -         z(r)
 -         / \
 -      y(r)  *
 -     /   \
 -    *     *
 - --->
 -       y(r)
 -      / \
 -     /   \
 -   x(b)  z(b)
 -   / \   / \
 -  *   * *   *
 -}
unbalancedRBTreeRightMiddle :: RedBlackTreeF' Char
unbalancedRBTreeRightMiddle = 
        In (RedBlackTreeNodeF Black 
                (In EmptyRedBlackTreeF)
                'x'
                (In (RedBlackTreeNodeF Red
                        (In (RedBlackTreeNodeF Red 
                                (In EmptyRedBlackTreeF)
                                'y' 
                                (In EmptyRedBlackTreeF)))
                        'z'
                        (In EmptyRedBlackTreeF))))

rightMiddleBalancedAsExpected = 
        testCase "balance right middle RB tree as expected" (
                assertEqual [] 
                        balancedRBTree 
                        (cata balanceRBAlg unbalancedRBTreeRightMiddle))

{-
 -       x(b)
 -      / \
 -     /   \
 -    *    y(r)
 -         / \
 -        *  z(r)
 -          /   \
 -         *     *
 - --->
 -       y(r)
 -      / \
 -     /   \
 -   x(b)  z(b)
 -   / \   / \
 -  *   * *   *
 -}
unbalancedRBTreeRightRight :: RedBlackTreeF' Char
unbalancedRBTreeRightRight = 
        In (RedBlackTreeNodeF Black 
                (In EmptyRedBlackTreeF)
                'x'
                (In (RedBlackTreeNodeF Red
                        (In EmptyRedBlackTreeF)
                        'y'
                        (In (RedBlackTreeNodeF Red 
                                (In EmptyRedBlackTreeF)
                                'z' 
                                (In EmptyRedBlackTreeF))))))

rightRightBalancedAsExpected = 
        testCase "balance right right RB tree as expected" (
                assertEqual [] 
                        balancedRBTree 
                        (cata balanceRBAlg unbalancedRBTreeRightRight))

{-
 -       z(b)
 -      / \
 -     /   \
 -   y(r)   *
 -   / \
 - x(r)
 - /  \
 - *   *
 - --->
 -       y(r)
 -      / \
 -     /   \
 -   x(b)  z(b)
 -   / \   / \
 -  *   * *   *
 -}
unbalancedRBTreeLeftLeft :: RedBlackTreeF' Char
unbalancedRBTreeLeftLeft = 
        In (RedBlackTreeNodeF Black 
                (In (RedBlackTreeNodeF Red
                        (In (RedBlackTreeNodeF Red 
                                (In EmptyRedBlackTreeF)
                                'x' 
                                (In EmptyRedBlackTreeF)))
                        'y'
                        (In EmptyRedBlackTreeF)))
                'z'
                (In EmptyRedBlackTreeF))

leftLeftBalancedAsExpected = 
        testCase "balance left left RB tree as expected" (
                assertEqual [] 
                        balancedRBTree 
                        (cata balanceRBAlg unbalancedRBTreeLeftMiddle))

