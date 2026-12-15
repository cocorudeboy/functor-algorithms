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
        , mergeSwapsChildrenAndRepairsRanks
        , publicHeapsClearReuseFlags
        , reusedSubtreeIsNotFolded
        , mergeWithEmptyReusesOtherHeap
        , insertingNewMinimumReusesOldHeap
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

mergeSwapsChildrenAndRepairsRanks :: TestTree
mergeSwapsChildrenAndRepairsRanks =
        testCase "merge reranks new nodes without changing reused heaps" $ do
                let left = heapNode 1 (singletonHeap 5) (singletonHeap 8)
                    right = heapNode 2 (singletonHeap 4) (singletonHeap 7)
                    seven = heapNode 7 (singletonHeap 8) emptyHeap
                    two = heapNode 2 (singletonHeap 4) seven
                    expected = heapNode 1 two (singletonHeap 5)
                    merged = mergeHeaps left right
                assertEqual [] expected merged
                assertEqual [] [1, 2, 4, 5, 7, 8] (drainHeap merged)
                assertBool "swapped merge satisfies heap invariants" (validHeap merged)

publicHeapsClearReuseFlags :: TestTree
publicHeapsClearReuseFlags =
        testCase "merge clears temporary reuse flags" $ do
                let left = insertValues [8, 1, 6, 3]
                    right = insertValues [7, 2, 9, 1]
                assertBool "inserted heap has no reuse flags" (noReuseFlags left)
                assertBool "merged heap has no reuse flags" (noReuseFlags (mergeHeaps left right))
                case popMin (mergeHeaps left right) of
                        Nothing -> assertFailure "nonempty heap did not pop"
                        Just (_, remaining) ->
                                assertBool "popped heap has no reuse flags" (noReuseFlags remaining)

reusedSubtreeIsNotFolded :: TestTree
reusedSubtreeIsNotFolded =
        testCase "para does not evaluate beneath a reused subtree" $
                case para mergeHeapAlg (In (HeapNodeF 7 1 True undefined undefined)) of
                        In (HeapNodeF 7 1 False _ _) -> return ()
                        _ -> assertFailure "reuse flag was not cleared"

mergeWithEmptyReusesOtherHeap :: TestTree
mergeWithEmptyReusesOtherHeap =
        testCase "merging with an empty heap reuses the other heap without folding it" $ do
                let heap = In (HeapNodeF 7 1 False undefined undefined) :: LeftistHeap' Int
                case mergeHeaps emptyHeap heap of
                        In (HeapNodeF 7 1 False _ _) -> return ()
                        _ -> assertFailure "left-empty merge did not reuse the other heap"
                case mergeHeaps heap emptyHeap of
                        In (HeapNodeF 7 1 False _ _) -> return ()
                        _ -> assertFailure "right-empty merge did not reuse the other heap"

insertingNewMinimumReusesOldHeap :: TestTree
insertingNewMinimumReusesOldHeap =
        testCase "inserting a new minimum reuses the old heap" $
                case insertHeap 0 (In (HeapNodeF 5 1 False undefined undefined) :: LeftistHeap' Int) of
                        In (HeapNodeF 0 1 False (In (HeapNodeF 5 1 False _ _)) (In EmptyHeapF)) -> return ()
                        _ -> assertFailure "old heap was not reused under the new minimum"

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
validHeap (In (HeapNodeF value rank _ left right)) =
        rank == heapRank right + 1
                && heapRank left >= heapRank right
                && validHeap left
                && validHeap right
                && childAtLeast value left
                && childAtLeast value right

noReuseFlags :: LeftistHeap' a -> Bool
noReuseFlags (In EmptyHeapF) = True
noReuseFlags (In (HeapNodeF _ _ reused left right)) =
        not reused && noReuseFlags left && noReuseFlags right

childAtLeast :: Ord a => a -> LeftistHeap' a -> Bool
childAtLeast _ (In EmptyHeapF) = True
childAtLeast value (In (HeapNodeF childValue _ _ _ _)) = value <= childValue
