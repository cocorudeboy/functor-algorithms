module Poison.Algorithms.LeftistHeap where

import Poison.DataStructures.Fix
import Poison.DataStructures.LeftistHeapF
import Poison.DataStructures.ListF

{- A True node marks a reused subtree during a merge. para returns its original
 - children without forcing their recursive folds. False nodes are newly built
 - by the merge and need their ranks repaired. Public heaps contain only False
 - nodes, so the flag does not affect their meaning.
 -}
mergeHeaps :: Ord a => LeftistHeap' a -> LeftistHeap' a -> LeftistHeap' a
mergeHeaps left right =
        para mergeHeapAlg (apo buildMergeCoAlg (left, right))

buildMergeCoAlg :: Ord a => RCoalgebra (LeftistHeapF a) (LeftistHeap' a, LeftistHeap' a)
buildMergeCoAlg (In EmptyHeapF, In EmptyHeapF) = EmptyHeapF
buildMergeCoAlg (In EmptyHeapF, In (HeapNodeF value rank _ leftChild rightChild)) =
        HeapNodeF value rank True (Left leftChild) (Left rightChild)
buildMergeCoAlg (In (HeapNodeF value rank _ leftChild rightChild), In EmptyHeapF) =
        HeapNodeF value rank True (Left leftChild) (Left rightChild)
buildMergeCoAlg
        ( leftHeap@(In (HeapNodeF leftValue _ _ leftLeft leftRight))
        , rightHeap@(In (HeapNodeF rightValue _ _ rightLeft rightRight))
        ) =
        case compare leftValue rightValue of
                GT ->
                        HeapNodeF rightValue 0 False
                                (Left (case rightLeft of
                                        In EmptyHeapF -> emptyHeap
                                        In (HeapNodeF value rank _ left right) ->
                                                In (HeapNodeF value rank True left right)))
                                (Right (rightRight, leftHeap))
                _ ->
                        HeapNodeF leftValue 0 False
                                (Left (case leftLeft of
                                        In EmptyHeapF -> emptyHeap
                                        In (HeapNodeF value rank _ left right) ->
                                                In (HeapNodeF value rank True left right)))
                                (Right (leftRight, rightHeap))

mergeHeapAlg :: RAlgebra (LeftistHeapF a) (LeftistHeap' a)
mergeHeapAlg EmptyHeapF = emptyHeap
mergeHeapAlg (HeapNodeF value rank True (originalLeft, _) (originalRight, _)) =
        In (HeapNodeF value rank False originalLeft originalRight)
mergeHeapAlg (HeapNodeF value _ False (_, left) (_, right)) =
        case (left, right) of
                (In EmptyHeapF, In EmptyHeapF) ->
                        In (HeapNodeF value 1 False left right)
                (In EmptyHeapF, In (HeapNodeF _ _ _ _ _)) ->
                        In (HeapNodeF value 1 False right left)
                (In (HeapNodeF _ _ _ _ _), In EmptyHeapF) ->
                        In (HeapNodeF value 1 False left right)
                (In (HeapNodeF _ leftRank _ _ _), In (HeapNodeF _ rightRank _ _ _))
                        | leftRank >= rightRank ->
                                In (HeapNodeF value (rightRank + 1) False left right)
                        | otherwise ->
                                In (HeapNodeF value (leftRank + 1) False right left)

insertHeap :: Ord a => a -> LeftistHeap' a -> LeftistHeap' a
insertHeap value = mergeHeaps (singletonHeap value)

peekMin :: LeftistHeap' a -> Maybe a
peekMin (In EmptyHeapF) = Nothing
peekMin (In (HeapNodeF value _ _ _ _)) = Just value

popMin :: Ord a => LeftistHeap' a -> Maybe (a, LeftistHeap' a)
popMin (In EmptyHeapF) = Nothing
popMin (In (HeapNodeF value _ _ left right)) =
        Just (value, mergeHeaps left right)

heapFromList :: Ord a => ListF' a -> LeftistHeap' a
heapFromList = cata heapFromListAlg

heapFromListAlg :: Ord a => Algebra (ListF a) (LeftistHeap' a)
heapFromListAlg NilF = emptyHeap
heapFromListAlg (ConsF value heap) = insertHeap value heap

heapToList :: Ord a => LeftistHeap' a -> ListF' a
heapToList = apo heapToListCoAlg

heapToListCoAlg :: Ord a => RCoalgebra (ListF a) (LeftistHeap' a)
heapToListCoAlg (In EmptyHeapF) = NilF
heapToListCoAlg (In (HeapNodeF value _ _ left right)) =
        ConsF value (Right (mergeHeaps left right))

heapSort :: Ord a => ListF' a -> ListF' a
heapSort = heapToList . heapFromList
