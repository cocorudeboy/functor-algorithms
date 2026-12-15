{-# LANGUAGE DeriveFunctor #-}

module Poison.DataStructures.LeftistHeapF where

import Poison.DataStructures.Fix

{- A leftist heap keeps its shortest path to an empty subtree on the right.
 - The rank is the length of that path; an empty heap has rank zero.
 -
 - Build heaps with heapNode and the operations in Poison.Algorithms.LeftistHeap
 - rather than In so that the rank and child ordering remain correct.
 -}
data LeftistHeapF a r = EmptyHeapF | HeapNodeF a Int Bool r r deriving (Eq, Show, Functor)


type LeftistHeap' a = Fix (LeftistHeapF a)

emptyHeap :: LeftistHeap' a
emptyHeap = In EmptyHeapF

heapRank :: LeftistHeap' a -> Int
heapRank (In EmptyHeapF) = 0
heapRank (In (HeapNodeF _ rank _ _ _)) = rank

singletonHeap :: a -> LeftistHeap' a
singletonHeap value = heapNode value emptyHeap emptyHeap

heapNode :: a -> LeftistHeap' a -> LeftistHeap' a -> LeftistHeap' a
heapNode value left right
        | heapRank left >= heapRank right =
                In (HeapNodeF value (heapRank right + 1) False left right)
        | otherwise =
                In (HeapNodeF value (heapRank left + 1) False right left)
