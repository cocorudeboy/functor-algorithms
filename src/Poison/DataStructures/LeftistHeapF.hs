module Poison.DataStructures.LeftistHeapF where

import Poison.DataStructures.Fix

{- A leftist heap keeps its shortest path to an empty subtree on the right.
 - The rank is the length of that path; an empty heap has rank zero.
 -
 - Build heaps with heapNode and the operations in Poison.Algorithms.LeftistHeap
 - rather than In so that the rank and child ordering remain correct.
 -}
data LeftistHeapF a r = EmptyHeapF | HeapNodeF Int a r r deriving (Eq, Show)

instance Functor (LeftistHeapF a) where
        fmap _ EmptyHeapF = EmptyHeapF
        fmap f (HeapNodeF rank value left right) =
                HeapNodeF rank value (f left) (f right)

type LeftistHeap' a = Fix (LeftistHeapF a)

emptyHeap :: LeftistHeap' a
emptyHeap = In EmptyHeapF

heapRank :: LeftistHeap' a -> Int
heapRank (In EmptyHeapF) = 0
heapRank (In (HeapNodeF rank _ _ _)) = rank

singletonHeap :: a -> LeftistHeap' a
singletonHeap value = heapNode value emptyHeap emptyHeap

heapNode :: a -> LeftistHeap' a -> LeftistHeap' a -> LeftistHeap' a
heapNode value left right
        | heapRank left >= heapRank right =
                In (HeapNodeF (heapRank right + 1) value left right)
        | otherwise =
                In (HeapNodeF (heapRank left + 1) value right left)
