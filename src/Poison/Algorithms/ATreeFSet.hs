module Poison.Algorithms.ATreeFSet where

import Poison.Algorithms.ATreeFUtils
import Poison.DataStructures.ATreeF
import Poison.DataStructures.Fix
import Poison.DataStructures.ConcatTreeInterim
import Poison.DataStructures.UnionTreeInterim

-- This is the first time using a para
--memberATreeFPAlg :: Ord a => a -> ATreeF a (ATreeF' a, Bool) -> Bool
-- O(logn) because of laziness
memberATreeFSetPAlg :: Ord a => a -> RAlgebra (ATreeF a) Bool
memberATreeFSetPAlg _ EmptyATreeF  = False
memberATreeFSetPAlg elem (NodeATreeF a n (_, left) (_, right)) = 
        case compare elem a of
          EQ -> True
          LT -> left
          GT -> right

{- This is O(logn) because of laziness. Left is never evaluated if
    prevLeft is used. Right is never evaluated if prevRight is used.
    -}
insertATreeFSetPAlg :: Ord a => a -> RAlgebra (ATreeF a) (ATreeF' a)
insertATreeFSetPAlg elem EmptyATreeF = In (NodeATreeF elem 1 (In EmptyATreeF) (In EmptyATreeF))
insertATreeFSetPAlg elem (NodeATreeF cur _ (prevLeft, left) (prevRight, right))
        | elem < cur = bATreeConstruct cur left prevRight
        | elem > cur = bATreeConstruct cur prevLeft right
        | otherwise = nATreeConstruct cur prevLeft prevRight

deleteATreeFSetPAlg :: Ord a => a -> RAlgebra (ATreeF a) (ATreeF' a)
deleteATreeFSetPAlg _ EmptyATreeF = In EmptyATreeF
deleteATreeFSetPAlg elem (NodeATreeF cur _ (prevLeft, left) (prevRight, right))
        | elem < cur = bATreeConstruct elem left prevRight
        | elem > cur = bATreeConstruct elem prevLeft right
        | otherwise = makeTreeWithoutHead prevLeft prevRight

concatSetAlg :: Ord a => RAlgebra (ConcatTreeInterim a (ATreeF' a)) (ATreeF' a)
concatSetAlg EmptyInterim = In EmptyATreeF
concatSetAlg (Id tree) = tree
concatSetAlg (InsertInterim a (prevTree, tree)) = 
        para (insertATreeFSetPAlg a) tree
concatSetAlg (RebalanceInterim (prevLeft, left) cur (prevRight, right)) = 
        bATreeConstruct cur left right

concat3Set :: Ord a => a -> ATreeF' a -> ATreeF' a -> ATreeF' a
concat3Set v l r =  para concatSetAlg (apo (buildConcatPCoAlg v) (l, r))

-- return a tree with all elements less than elem
splitLtSetPAlg :: Ord a => a -> RAlgebra (ATreeF a) (ATreeF' a)
splitLtSetPAlg elem EmptyATreeF = In EmptyATreeF
splitLtSetPAlg elem (NodeATreeF cur _ (prevLeft, left) (prevRight, right))
        | elem < cur = left
        | elem > cur = concat3Set cur prevLeft right
        | otherwise = prevLeft

-- return a tree with all elements greater than elem
splitGtSetPAlg :: Ord a => a -> RAlgebra (ATreeF a) (ATreeF' a)
splitGtSetPAlg elem EmptyATreeF = In EmptyATreeF
splitGtSetPAlg elem (NodeATreeF cur _ (prevLeft, left) (prevRight, right))
        | elem > cur = right
        | elem < cur = concat3Set cur left prevRight
        | otherwise = prevRight

buildUnionATreeFSetCoAlg :: Ord a => RCoalgebra (UnionTreeInterim a (ATreeF' a)) (ATreeF' a, ATreeF' a)
buildUnionATreeFSetCoAlg (In EmptyATreeF, tree2) =
        UnionId tree2
buildUnionATreeFSetCoAlg (tree1, In EmptyATreeF) =
        UnionId tree1
buildUnionATreeFSetCoAlg (tree1, In (NodeATreeF curL _ leftR rightR)) =
        ConcatUnionOp curL (Right (lSplit, leftR)) (Right (rSplit, rightR))
                where
                        lSplit = para (splitLtSetPAlg curL) tree1
                        rSplit = para (splitGtSetPAlg curL) tree1

unionSetAlg :: Ord a => RAlgebra (UnionTreeInterim a (ATreeF' a)) (ATreeF' a)
unionSetAlg EmptyUnionInterim = In EmptyATreeF
unionSetAlg (UnionId tree) = tree
unionSetAlg (ConcatUnionOp cur (prevLeft, left) (prevRight, right)) = concat3Set cur left right

unionSet :: Ord a => ATreeF' a -> ATreeF' a -> ATreeF' a
unionSet map1 map2 = para unionSetAlg (apo buildUnionATreeFSetCoAlg (map1, map2))

{-
   We cannot use not yet complete branches of a CoAlg
   as a parameter to a function. The CoAlg must finish before
   it can be used
-}
