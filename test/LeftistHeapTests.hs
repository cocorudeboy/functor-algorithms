module LeftistHeapTests where

import Data.List (sort)

import Poison.Algorithms.LeftistHeap
import Poison.DataStructures.Fix
import Poison.DataStructures.LeftistHeapF
import Poison.DataStructures.ListF
import Test.Tasty
import Test.Tasty.HUnit

heapTests :: TestTree
heapTests = testGroup "Leftist heap tests"
        [ emptyHeapOperations
        , singletonHeapOperations
        , insertsPreserveInvariants
        , insertOrderDoesNotChangeOutput
        , duplicatesAreRetained
        , mergingPreservesAllElements
        , emptyHeapIsMergeIdentity
        , popAfterMergePreservesOriginalHeap
        , heapSortProducesSortedList
        ]

emptyHeapOperations :: TestTree
emptyHeapOperations = testCase "empty heap has no minimum or pop result" $ do
        assertEqual [] Nothing (peekMin (emptyHeap :: LeftistHeap' Int))
        assertEqual [] Nothing (popMin (emptyHeap :: LeftistHeap' Int))

singletonHeapOperations :: TestTree
singletonHeapOperations = testCase "singleton heap can be popped once" $ do
        let heap = insertHeap 7 emptyHeap
        assertEqual [] (Just 7) (peekMin heap)
        assertEqual [] (Just (7, emptyHeap)) (popMin heap)
        assertBool "singleton satisfies heap invariants" (validHeap heap)

insertsPreserveInvariants :: TestTree
insertsPreserveInvariants =
        testCase "successive inserts preserve order and rank invariants" $
                assertBool [] (validHeap mixedHeap)

insertOrderDoesNotChangeOutput :: TestTree
insertOrderDoesNotChangeOutput =
        testCase "different insertion orders produce the same drained elements" $ do
                assertEqual [] (sort mixedValues) (drainHeap mixedHeap)
                assertEqual [] (sort mixedValues) (drainHeap ascendingHeap)
                assertEqual [] (sort mixedValues) (drainHeap descendingHeap)
                assertBool "ascending insertion preserves invariants" (validHeap ascendingHeap)
                assertBool "descending insertion preserves invariants" (validHeap descendingHeap)

duplicatesAreRetained :: TestTree
duplicatesAreRetained = testCase "duplicate values are retained" $
        assertEqual [] [2, 2, 2, 3, 3] (drainHeap (insertValues [3, 2, 3, 2, 2]))

mergingPreservesAllElements :: TestTree
mergingPreservesAllElements = testCase "merge retains elements and invariants" $ do
        let left = insertValues [8, 1, 6, 3]
            right = insertValues [7, 2, 9, 1]
            merged = mergeHeaps left right
        assertEqual [] [1, 1, 2, 3, 6, 7, 8, 9] (drainHeap merged)
        assertBool "merged heap satisfies heap invariants" (validHeap merged)

emptyHeapIsMergeIdentity :: TestTree
emptyHeapIsMergeIdentity = testCase "merging empty heaps returns the other heap" $ do
        assertEqual [] mixedHeap (mergeHeaps emptyHeap mixedHeap)
        assertEqual [] mixedHeap (mergeHeaps mixedHeap emptyHeap)
        assertEqual [] emptyHeap (mergeHeaps (emptyHeap :: LeftistHeap' Int) emptyHeap)

popAfterMergePreservesOriginalHeap :: TestTree
popAfterMergePreservesOriginalHeap =
        testCase "heap operations are persistent" $ do
                let original = insertValues [5, 3, 4]
                    inserted = insertHeap 1 original
                assertEqual [] [1, 3, 4, 5] (drainHeap inserted)
                assertEqual [] [3, 4, 5] (drainHeap original)
                case popMin original of
                        Nothing -> assertFailure "nonempty heap did not pop"
                        Just (value, remaining) -> do
                                assertEqual [] 3 value
                                assertEqual [] [4, 5] (drainHeap remaining)
                                assertEqual [] [3, 4, 5] (drainHeap original)
                                assertBool "popped heap satisfies heap invariants" (validHeap remaining)

heapSortProducesSortedList :: TestTree
heapSortProducesSortedList = testCase "heap sort handles duplicates and negatives" $ do
        assertEqual [] (toList (sort mixedValues)) (heapSort (toList mixedValues))
        assertEqual [] (In NilF) (heapSort (In NilF :: ListF' Int))
        assertEqual [] (toList "aabccz") (heapSort (toList "czabca"))

mixedValues :: [Int]
mixedValues = [8, -3, 5, 0, 8, -1, 2, 5, 4]

mixedHeap :: LeftistHeap' Int
mixedHeap = insertValues mixedValues

ascendingHeap :: LeftistHeap' Int
ascendingHeap = insertValues (sort mixedValues)

descendingHeap :: LeftistHeap' Int
descendingHeap = insertValues (reverse (sort mixedValues))

insertValues :: Ord a => [a] -> LeftistHeap' a
insertValues = heapFromList . toList

toList :: [a] -> ListF' a
toList = foldr (\value rest -> In (ConsF value rest)) (In NilF)

drainHeap :: Ord a => LeftistHeap' a -> [a]
drainHeap heap = case popMin heap of
        Nothing -> []
        Just (value, remaining) -> value : drainHeap remaining

validHeap :: Ord a => LeftistHeap' a -> Bool
validHeap (In EmptyHeapF) = True
validHeap (In (HeapNodeF rank value left right)) =
        rank == heapRank right + 1
                && heapRank left >= heapRank right
                && validHeap left
                && validHeap right
                && childAtLeast value left
                && childAtLeast value right

childAtLeast :: Ord a => a -> LeftistHeap' a -> Bool
childAtLeast _ (In EmptyHeapF) = True
childAtLeast value (In (HeapNodeF _ childValue _ _)) = value <= childValue
