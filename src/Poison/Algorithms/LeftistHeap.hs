module Poison.Algorithms.LeftistHeap where

import Poison.DataStructures.Fix
import Poison.DataStructures.LeftistHeapF
import Poison.DataStructures.ListF

{- Merge two leftist heaps by reusing unchanged subtrees and following only
 - their right spines. A Left child is already complete; a Right child still
 - needs to be merged. mergeApo gives the algebra both the original children
 - and the recursively completed children so it can calculate each new rank
 - without traversing unchanged subtrees.
 -}
mergeHeaps :: Ord a => LeftistHeap' a -> LeftistHeap' a -> LeftistHeap' a
mergeHeaps left right = mergeApo mergeHeapCoAlg mergeHeapAlg (left, right)

mergeHeapCoAlg :: Ord a => RCoalgebra (LeftistHeapF a) (LeftistHeap' a, LeftistHeap' a)
mergeHeapCoAlg (In EmptyHeapF, heap) = fmap Left (out heap)
mergeHeapCoAlg (heap, In EmptyHeapF) = fmap Left (out heap)
mergeHeapCoAlg
        ( In (HeapNodeF _ leftValue leftLeft leftRight)
        , rightHeap@(In (HeapNodeF _ rightValue _ _))
        )
        | leftValue <= rightValue =
                HeapNodeF 0 leftValue
                        (Left leftLeft)
                        (Right (leftRight, rightHeap))
mergeHeapCoAlg
        ( leftHeap@(In (HeapNodeF _ _ _ _))
        , In (HeapNodeF _ rightValue rightLeft rightRight)
        ) =
                HeapNodeF 0 rightValue
                        (Left rightLeft)
                        (Right (rightRight, leftHeap))

mergeHeapAlg :: RAlgebra (LeftistHeapF a) (LeftistHeap' a)
mergeHeapAlg EmptyHeapF = emptyHeap
mergeHeapAlg (HeapNodeF _ value (originalLeft, _) (_, mergedRight)) =
        heapNode value originalLeft mergedRight

mergeApo :: RCoalgebra (LeftistHeapF a) b
         -> RAlgebra (LeftistHeapF a) (LeftistHeap' a) -> b -> LeftistHeap' a
mergeApo rCoalg rAlg = go
        where go seed = rAlg (fmap combine (rCoalg seed))
              combine (Left tree) = (tree, tree)
              combine (Right seed) = (merged, merged)
                      where merged = go seed

insertHeap :: Ord a => a -> LeftistHeap' a -> LeftistHeap' a
insertHeap value = mergeHeaps (singletonHeap value)

peekMin :: LeftistHeap' a -> Maybe a
peekMin (In EmptyHeapF) = Nothing
peekMin (In (HeapNodeF _ value _ _)) = Just value

popMin :: Ord a => LeftistHeap' a -> Maybe (a, LeftistHeap' a)
popMin (In EmptyHeapF) = Nothing
popMin (In (HeapNodeF _ value left right)) =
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
heapToListCoAlg (In (HeapNodeF _ value left right)) =
        ConsF value (Right (mergeHeaps left right))

heapSort :: Ord a => ListF' a -> ListF' a
heapSort = heapToList . heapFromList
