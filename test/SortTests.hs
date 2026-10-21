module SortTests where

import Poison.Algorithms.BubbleSort
import Poison.Algorithms.InsertionSort
import Poison.Algorithms.MergeSort
import Poison.Algorithms.QuickSort
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

import  Test.Tasty.HUnit (assertEqual, testCase)

-- Bubble Sort
unsortedBSList = In (ConsF 1 (In (ConsF 2 (In (ConsF 9 (In (ConsF 1 (In (ConsF 1 (In (ConsF 3 (In (ConsF 5 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 4 (In (ConsF 1 (In (ConsF 1 (In NilF))))))))))))))))))))))))))

expectedSortedBSList = In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 4 (In (ConsF 5 (In (ConsF 9 (In NilF)))))))))))))))))))))))))) 

bubbleSortAsExpected = testCase "bubble sort produces properly sorted list" $ assertEqual [] expectedSortedBSList (bubbleSort unsortedBSList)

-- Insertion Sort
unsortedISList = In (ConsF 1 (In (ConsF 2 (In (ConsF 9 (In (ConsF 1 (In (ConsF 1 (In (ConsF 3 (In (ConsF 5 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 4 (In (ConsF 1 (In (ConsF 1 (In NilF))))))))))))))))))))))))))

expectedSortedISList = In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 4 (In (ConsF 5 (In (ConsF 9 (In NilF)))))))))))))))))))))))))) 

insertionSortAsExpected = testCase "insertion sort produces properly sorted list" $ assertEqual [] expectedSortedISList (bubbleSort unsortedISList)

--MergeSort
unsortedMSList = In (ConsF 1 (In (ConsF 2 (In (ConsF 9 (In (ConsF 1 (In (ConsF 1 (In (ConsF 3 (In (ConsF 5 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 4 (In (ConsF 1 (In (ConsF 1 (In NilF))))))))))))))))))))))))))

expectedSortedMSList = In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 4 (In (ConsF 5 (In (ConsF 9 (In NilF)))))))))))))))))))))))))) 

mergeSortAsExpected = testCase "merge sort produces properly sorted list" $ assertEqual [] expectedSortedMSList (mergeSort unsortedMSList)

--QuickSort
unsortedQSList = In (ConsF 1 (In (ConsF 2 (In (ConsF 9 (In (ConsF 1 (In (ConsF 1 (In (ConsF 3 (In (ConsF 5 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 4 (In (ConsF 1 (In (ConsF 1 (In NilF))))))))))))))))))))))))))

expectedSortedQSList = In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 4 (In (ConsF 5 (In (ConsF 9 (In NilF)))))))))))))))))))))))))) 

quickSortAsExpected = testCase "quick sort produces properly sorted list" $ assertEqual [] expectedSortedQSList (quickSort unsortedQSList)

unsortedQSList2 = In (ConsF 7 (In (ConsF 2 (In (ConsF 9 (In (ConsF 1 (In (ConsF 8 (In (ConsF 3 (In (ConsF 5 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 4 (In (ConsF 1 (In (ConsF 1 (In NilF))))))))))))))))))))))))))

expectedSortedQSList2 = In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 4 (In (ConsF 5 (In (ConsF 7 (In (ConsF 8 (In (ConsF 9 (In NilF)))))))))))))))))))))))))) 

quickSortAsExpected2 = testCase "quick sort produces properly sorted list 2" $ assertEqual [] expectedSortedQSList2 (quickSort unsortedQSList2)
