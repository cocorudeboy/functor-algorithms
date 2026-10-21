module Poison.Algorithms.MergeSort where

import Poison.Algorithms.Utils
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.LeafBTreeF

{-
 - Tree a r r = EmptyTree | Leaf a | Node r r 
 -}
mergeSort :: Ord a => ListF' a -> ListF' a
mergeSort list = cata mergeSortTreeToListAlg (ana listToLeafBTreeFCoAlg list)

splitListAlg :: ListF a (Int, ListF' a, ListF' a) -> (Int, ListF' a, ListF' a)
splitListAlg NilF = (0, In NilF, In NilF)
splitListAlg (ConsF head (count, In NilF, In NilF)) = (count + 1, In (ConsF head (In NilF)), In NilF)
splitListAlg (ConsF head (count, list1, list2)) = 
        if even count then (count + 1, In (ConsF head list1), list2)
        else (count + 1, list1, In (ConsF head list2))

listToLeafBTreeFCoAlg :: ListF' a -> LeafBTreeF a (ListF' a)
listToLeafBTreeFCoAlg (In NilF) = EmptyLeafBTreeF
listToLeafBTreeFCoAlg (In (ConsF a (In NilF))) = LeafBTreeLeafF a
listToLeafBTreeFCoAlg list = LeafBTreeNodeF leftList rightList
        where (_, leftList, rightList) = cata splitListAlg list

mergeSortTreeToListAlg :: Ord a => LeafBTreeF a (ListF' a) -> ListF' a
mergeSortTreeToListAlg EmptyLeafBTreeF = In NilF
mergeSortTreeToListAlg (LeafBTreeLeafF a) = In (ConsF a (In NilF))
mergeSortTreeToListAlg (LeafBTreeNodeF l  r) = ana mergeTwoListsCoAlg (l, r) 
