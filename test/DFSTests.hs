module DFSTests where

import Poison.Algorithms.DFS
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.BranchBTreeF
import Poison.DataStructures.BranchRoseTreeF

import Test.Tasty.HUnit (assertEqual, testCase)

{--         6
 -       /     \
 -       3       7
 -     /  \     / \
 -    4    1   1   1
 -   / \
 -  1   1
 --}
branchBTree :: BranchBTreeF' Int
branchBTree = 
        In (BranchBTreeNodeF (
                In (BranchBTreeNodeF (
                        In (BranchBTreeNodeF (
                                In (BranchBTreeNodeF (In EmptyBranchBTreeF) 1 (In EmptyBranchBTreeF)))
                                4 (
                                In (BranchBTreeNodeF (In EmptyBranchBTreeF) 1 (In EmptyBranchBTreeF)))))
                        3 (
                        In (BranchBTreeNodeF (In EmptyBranchBTreeF) 1 (In EmptyBranchBTreeF)))))
                6 (
                In (BranchBTreeNodeF (
                        In (BranchBTreeNodeF (In EmptyBranchBTreeF) 1 (In EmptyBranchBTreeF)))
                        7 (
                        In (BranchBTreeNodeF (In EmptyBranchBTreeF) 1 (In EmptyBranchBTreeF))))))
  

{-- PreOrder should be:
 - [6, 3, 4, 1, 1, 1, 7, 1, 1]
 --}
expectedBranchBTreePreOrderList = In (ConsF 6 (In (ConsF 3 (In (ConsF 4 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 7 (In (ConsF 1 (In (ConsF 1 (In NilF))))))))))))))))))


branchBTreePreOrderAsExpected = testCase "preOrder MooTree output array as expected" $ assertEqual [] expectedBranchBTreePreOrderList (cata preOrderBranchBTreeAlg branchBTree) 

{-- InOrder should be:
 - [1, 4, 1, 3, 1, 6, 1, 7, 1]
 --}

expectedBranchBTreeInOrderList = In (ConsF 1 (In (ConsF 4 (In (ConsF 1 (In (ConsF 3 (In (ConsF 1 (In (ConsF 6 (In (ConsF 1 (In (ConsF 7 (In (ConsF 1 (In NilF))))))))))))))))))

branchBTreeInOrderAsExpected = testCase "inOrder MooTree output array as expected" $ assertEqual [] expectedBranchBTreeInOrderList (cata inOrderBranchBTreeAlg branchBTree)


{-- PostOrder should be:
 - [1 1 4 1 3 1 1 7 6]
 --}

expectedBranchBTreePostOrderList = In (ConsF 1 (In (ConsF 1 (In (ConsF 4 (In (ConsF 1 (In (ConsF 3 (In (ConsF 1 (In (ConsF 1 (In (ConsF 7 (In (ConsF 6 (In NilF))))))))))))))))))

branchBTreePostOrderAsExpected = testCase "postOrder MooTree output array as expected" $ assertEqual [] expectedBranchBTreePostOrderList (cata postOrderBranchBTreeAlg branchBTree)

  {-
               1
             /   \
           /       \
          2          4
        /   \      /   \
      /      \   /      \
     9       3   1       1
    / \     /\
   1   1   /  \
          5    1
        /  \
       1    1
  --}
  -- Interestingly, roseleaf is never needed because there is already a Nil element in list
branchRoseTree :: BranchRoseTreeF' Int
branchRoseTree = 
        In (BranchRoseTreeNodeF 1 (In (ConsF (
                In (BranchRoseTreeNodeF 2 (In (ConsF (
                        In (BranchRoseTreeNodeF 9 (In (ConsF (
                                In (BranchRoseTreeNodeF 1 (In NilF))) (In (ConsF (
                                In (BranchRoseTreeNodeF 1 (In NilF))) (
                                In NilF))))))) (In (ConsF (
                        In (BranchRoseTreeNodeF 3 (In (ConsF (
                                In (BranchRoseTreeNodeF 5 (In (ConsF (
                                        In (BranchRoseTreeNodeF 1 (In NilF))) (In (ConsF (
                                        In (BranchRoseTreeNodeF 1 (In NilF))) (
                                        In NilF))))))) (In (ConsF (
                                In (BranchRoseTreeNodeF 1 (In NilF))) (
                                In NilF))))))) (
                        In NilF))))))) (In (ConsF (
                In (BranchRoseTreeNodeF 4 (In (ConsF (
                        In (BranchRoseTreeNodeF 1 (In NilF))) (In (ConsF (
                        In (BranchRoseTreeNodeF 1 (In NilF))) (
                        In NilF))))))) (
                In NilF))))))

{- Want to make sure we get the same result with leaves.
 -}
branchRoseTreeWithLeaves :: BranchRoseTreeF' Int
branchRoseTreeWithLeaves = 
        In (BranchRoseTreeNodeF 1 (In (ConsF (
                In (BranchRoseTreeNodeF 2 (In (ConsF (
                        In (BranchRoseTreeNodeF 9 (In (ConsF (
                                In (BranchRoseTreeNodeF 1 (In (ConsF (In EmptyBranchRoseTreeF) (In NilF))))) (In (ConsF (
                                In (BranchRoseTreeNodeF 1 (In (ConsF (In EmptyBranchRoseTreeF) (In NilF))))) (
                                In NilF))))))) (In (ConsF (
                        In (BranchRoseTreeNodeF 3 (In (ConsF (
                                In (BranchRoseTreeNodeF 5 (In (ConsF (
                                        In (BranchRoseTreeNodeF 1 (In (ConsF (In EmptyBranchRoseTreeF) (In NilF))))) (In (ConsF (
                                        In (BranchRoseTreeNodeF 1 (In (ConsF (In EmptyBranchRoseTreeF) (In NilF))))) (
                                        In NilF))))))) (In (ConsF (
                                In (BranchRoseTreeNodeF 1 (In NilF))) (
                                In NilF))))))) (
                        In NilF))))))) (In (ConsF (
                In (BranchRoseTreeNodeF 4 (In (ConsF (
                        In (BranchRoseTreeNodeF 1 (In NilF))) (In (ConsF (
                        In (BranchRoseTreeNodeF 1 (In NilF))) (
                        In NilF))))))) (
                In NilF))))))



{-- preOrder should be:
 - [1, 2, 9, 1, 1, 3, 5, 1, 1, 1,  4, 1, 1]
--}
expectedBranchRTreePreOrderList = In (ConsF 1 (In (ConsF 2 (In (ConsF 9 (In (ConsF 1 (In (ConsF 1 (In (ConsF 3 (In (ConsF 5 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 4 (In (ConsF 1 (In (ConsF 1 (In NilF))))))))))))))))))))))))))

branchRoseTreePreOrderAsExpected = testCase "preOrder RoseTree output array as expected" $ assertEqual [] expectedBranchRTreePreOrderList (cata preOrderBranchRoseTreeAlg branchRoseTree)

branchRoseTreeWithLeavesPreOrderAsExpected = testCase "preOrder RoseTree (with leaves) output array as expected" $ assertEqual [] expectedBranchRTreePreOrderList (cata preOrderBranchRoseTreeAlg branchRoseTreeWithLeaves)
 
{-- postOrder should be:
 - [1, 1, 9, 1, 1, 5, 1, 3, 2, 1, 1, 4, 1]
--}
expectedBranchRTreePostOrderList = In (ConsF 1 (In (ConsF 1 (In (ConsF 9 (In (ConsF 1 (In (ConsF 1 (In (ConsF 5 (In (ConsF 1 (In (ConsF 3 (In (ConsF 2 (In (ConsF 1 (In (ConsF 1 (In (ConsF 4 (In (ConsF 1 (In NilF))))))))))))))))))))))))))

branchRoseTreePostOrderAsExpected = testCase "postOrder RoseTree output array as expected" $ assertEqual [] expectedBranchRTreePostOrderList (cata postOrderBranchRoseTreeAlg branchRoseTree)

branchRoseTreeWithLeavesPostOrderAsExpected = testCase "postOrder RoseTree (with leaves) output array as expected" $ assertEqual [] expectedBranchRTreePostOrderList (cata postOrderBranchRoseTreeAlg branchRoseTreeWithLeaves)
