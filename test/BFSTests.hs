module BFSTests where

import Poison.Algorithms.BFS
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
      
{--
 - LevelOrder should be: 
 - [[6], [3, 7], [4, 1, 1, 1], [1, 1]]
 -}
expectedBranchBTreeLevelOrderList = In (ConsF (In (ConsF 6 (In NilF))) (In (ConsF (In (ConsF 3 (In (ConsF 7 (In NilF))))) (In (ConsF (In (ConsF 4 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In NilF))))))))) (In (ConsF (In (ConsF 1 (In (ConsF 1 (In NilF))))) (In NilF))))))))

levelOrderBranchBTreeAsExpected = testCase "levelOrder BranchBTree output array as expected" $ assertEqual [] expectedBranchBTreeLevelOrderList (cata levelOrderBranchBTreeAlg branchBTree)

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

expectedLevelOrderBranchRoseTreeList = In (ConsF (In (ConsF 1 (In NilF))) (In (ConsF (In (ConsF 2 (In (ConsF 4 (In NilF))))) (In (ConsF (In (ConsF 9 (In (ConsF 3 (In (ConsF 1 (In (ConsF 1 (In NilF))))))))) (In (ConsF (In (ConsF 1 (In (ConsF 1 (In (ConsF 5 (In (ConsF 1 (In NilF))))))))) (In (ConsF (In (ConsF 1 (In (ConsF 1 (In NilF))))) (In NilF))))))))))

levelOrderBranchRoseTreeAsExpected = testCase "levelOrder BranchRoseTree working as expected" $ assertEqual [] expectedLevelOrderBranchRoseTreeList (cata levelOrderBranchRoseTreeAlg branchRoseTree)

levelOrderBranchRoseTreeWithLeavesAsExpected = testCase "levelOrder BranchRoseTree (with leaves) working as expected" $ assertEqual [] expectedLevelOrderBranchRoseTreeList (cata levelOrderBranchRoseTreeAlg branchRoseTreeWithLeaves)
