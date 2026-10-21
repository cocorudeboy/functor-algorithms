module Poison.Algorithms.QuickSort where

import Poison.Algorithms.Utils

import Poison.DataStructures.BranchBTreeF
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

{- Note: In an algebra the left side has to be wrapped in a fix, in a coalgebra,
 - the right side has to be wrapped in a fix, there should be something where
 - niether side has to be wrapped in a fix
 - One solution is to use a hylomorphism --- build a fix and then destroy it
 -}

{- This is the other option to hylomorphism, passing the elem to use
 - for partitioning as a constant to the catamorphism
doPartition :: Ord a => a -> ListF' a  -> (ListF' a, ListF' a)
doPartition elem list =
        cata doPartitionAlg list where
                doPartitionAlg NilF = (In NilF, In NilF)
                doPartitionAlg (ConsF x xs) =
                        if x < elem then (In (ConsF x (fst xs)), snd xs)
                        else (fst xs, In (ConsF x (snd xs)))
-}
quickSort :: Ord a => ListF' a -> ListF' a
quickSort list = cata quickSortTreeToListAlg (ana listToPartitionBTreeCoAlg list)

quickSortTreeToListAlg :: BranchBTreeF a (ListF' a) -> ListF' a 
quickSortTreeToListAlg EmptyBranchBTreeF = In NilF
quickSortTreeToListAlg (BranchBTreeNodeF left a right) = 
        ana appendListCoAlg (left, ana appendListCoAlg (In (ConsF a (In NilF)), right))

-- Instead of recursing twice, use a tree to capture the call behavior
listToPartitionBTreeCoAlg :: Ord a => ListF' a -> BranchBTreeF a (ListF' a)
listToPartitionBTreeCoAlg (In NilF) = EmptyBranchBTreeF
listToPartitionBTreeCoAlg (In (ConsF a as)) = BranchBTreeNodeF smallList a largeList
        where (smallList, largeList) = 
                cata doPartitionFromProductAlg (ana buildDataProductListCoAlg (a, as))

{- This builds a list of [(elem, a), (elem, b) ...]
 - I think this will not be less efficient than passing elem as a parameter to the 
 - partition catamorphism because of the fusion property
 -}
buildDataProductListCoAlg :: (a, ListF' b) -> ListF (a, b) (a, ListF' b)
buildDataProductListCoAlg (a, In NilF) = NilF
buildDataProductListCoAlg (a, In (ConsF b bs)) = ConsF (a, b) (a, bs)

doPartitionFromProductAlg :: Ord a => ListF (a, a) (ListF' a, ListF' a) -> (ListF' a, ListF' a)
doPartitionFromProductAlg NilF = (In NilF, In NilF)
doPartitionFromProductAlg (ConsF a as) = 
        if cur < elem then (In (ConsF cur (fst as)), snd as)
        else (fst as, In (ConsF cur (snd as)))
                where 
                        elem = fst a
                        cur = snd a
