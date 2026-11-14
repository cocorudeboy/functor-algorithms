module Main (main) where

import BFSTests
import DecreaseAndConquerTests
import DynamicProgrammingTests
import FrequencyCountTests
import HelperMethodRecursionTests
import LeftistHeapTests
import SortTests
import DFSTests
import RBBalanceTests
import RBMapTests
import RBSetTests

import Test.Tasty

main :: IO ()
main = defaultMain unitTests

unitTests :: TestTree
unitTests = testGroup "Unit Tests" [bfsTests, frequencyCountTests, rbTreeTests, sortTests, dfsTests, decreaseAndConquerTests, helperMethodRecursionTests, dynamicProgrammingTests, heapTests]

bfsTests :: TestTree
bfsTests = testGroup "BFS Tests" [levelOrderBranchBTreeAsExpected, levelOrderBranchRoseTreeAsExpected, levelOrderBranchRoseTreeWithLeavesAsExpected]

frequencyCountTests :: TestTree
frequencyCountTests = testGroup "Frequency Count Algorithms Tests" [uniqueAsExpected1, uniqueAsExpected2, uniqueAsExpected3, wordCountAsExpectedSentence1, wordCountAsExpectedSentence2, rgbSetAsExpected1, rgbSetAsExpected2, missingNumberAsExpected1, missingNumberAsExpected2, characterModeAsExpected1, characterModeAsExpected2, sortDigitsAsExpected1, sortDigitsAsExpected2, getDuplicatesAsExpected1, getDuplicatesAsExpected2, anagramPairAsExpected1, anagramPairAsExpected2, anagramPalindromAsExpected1, anagramPalindromeAsExpected2]

rbTreeTests :: TestTree
rbTreeTests = testGroup "Red Black Tree balance/setmap tests" [leftMiddleBalancedAsExpected, leftLeftBalancedAsExpected, rightMiddleBalancedAsExpected, rightRightBalancedAsExpected, treeAsExpectedAfterInsert, memberAfterInsert, mapAsExpectedAfterInsert, lookUpAfterInsert]

sortTests :: TestTree
sortTests = testGroup "BubbleSort Tests" [bubbleSortAsExpected, insertionSortAsExpected, mergeSortAsExpected, quickSortAsExpected, quickSortAsExpected2]

dfsTests :: TestTree
dfsTests = testGroup "DFS Tests" [branchBTreePreOrderAsExpected, branchBTreeInOrderAsExpected, branchBTreePostOrderAsExpected, branchRoseTreePreOrderAsExpected, branchRoseTreeWithLeavesPreOrderAsExpected, branchRoseTreePostOrderAsExpected, branchRoseTreeWithLeavesPostOrderAsExpected]

decreaseAndConquerTests :: TestTree
decreaseAndConquerTests = testGroup "Decrease And Conquer Tests" [closestValAsExpected1, closestValAsExpected2]

helperMethodRecursionTests :: TestTree
helperMethodRecursionTests = testGroup "Helper Method Recursion Tests" [idListAsExpected, reverseListAsExpected, listPairsAsExpected, flattenAsExpected, mergeAsExpected]

dynamicProgrammingTests :: TestTree
dynamicProgrammingTests = testGroup "Dynamic Programming Tests" [latticePathsAE1, latticePathsAE2, coinSumAE1, coinSumAE2]
