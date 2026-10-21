module Poison.Algorithms.ATreeFUtils where

import Poison.DataStructures.ATreeF
import Poison.DataStructures.ConcatTreeInterim
import Poison.DataStructures.Fix

balancingWeight = 4

sizeATreeF :: ATreeF' a -> Int
sizeATreeF (In EmptyATreeF) = 0
sizeATreeF (In (NodeATreeF _ n _ _)) = n

minATreeFAlg :: RAlgebra (ATreeF a) (Maybe a)
minATreeFAlg (NodeATreeF cur _ (In EmptyATreeF, _) _) = Just cur
minATreeFAlg (NodeATreeF cur _ (_, left) _) = left
minATreeFAlg EmptyATreeF = Nothing

{- rotations for balancing -}
--single_L (a,x,T(b,_,y,z)) = N(b,N(a,x,y),z)
singleRotationL :: a -> Fix (ATreeF a) -> ATreeF' a -> ATreeF' a
singleRotationL a x (In (NodeATreeF b _ y z)) =
        nATreeConstruct b (nATreeConstruct a x y) z

--double_L (a,x,T(c,_,T(b,_,y1,y2),z)) = N(b,N(a,x,y1),N(c,y2,z))
doubleRotationL :: a -> Fix (ATreeF a) -> ATreeF' a -> ATreeF' a
doubleRotationL a x (In (NodeATreeF c _ (In (NodeATreeF b _ y1 y2)) z)) =
        nATreeConstruct b (nATreeConstruct a x y1) (nATreeConstruct c y2 z)

-- single_R (b,T(a,_,x,y),z) = N(a,x,N(b,y,z))
singleRotationR :: a -> Fix (ATreeF a) -> ATreeF' a -> ATreeF' a
singleRotationR b (In (NodeATreeF a _ x y)) z = 
        nATreeConstruct a x (nATreeConstruct b y z)

-- double_R (c,T(a,_,x,T(b,_,y1,y2)),z) = N(b,N(a,x,y1),N(c,y2,z))
doubleRotationR :: a -> Fix (ATreeF a) -> ATreeF' a -> ATreeF' a
doubleRotationR c (In (NodeATreeF a _ x (In (NodeATreeF b _ y1 y2)))) z =
        nATreeConstruct b (nATreeConstruct a x y1) (nATreeConstruct c y2 z)

-- Build a new tree from two trees
makeTreeWithoutHead :: ATreeF' a -> ATreeF' a -> ATreeF' a
makeTreeWithoutHead (In EmptyATreeF) r = r
makeTreeWithoutHead l (In EmptyATreeF) = l
makeTreeWithoutHead l r = case para minATreeFAlg r of 
                   Nothing -> l -- The right tree is empty
                   Just min -> bATreeConstruct min l (para delminAlg r)

-- Delete the smallest element of a tree
delminAlg :: RAlgebra (ATreeF a) (ATreeF' a)
delminAlg (NodeATreeF _ _ (In EmptyATreeF, _) (prevRight, _)) = prevRight
delminAlg (NodeATreeF cur _ (prevLeft, left) (prevRight, right)) = bATreeConstruct cur left prevRight
delmin _ = In EmptyATreeF

{-
This is the smart constructor that ensures that the size of the tree is
maintained correctly. The tree (v,l,r) must already be balanced.
-}
nATreeConstruct :: a -> ATreeF' a -> ATreeF' a -> ATreeF' a
nATreeConstruct v l r = In (NodeATreeF v (sizeATreeF l + sizeATreeF r) l r)

{-
b is used when the original tree was in balance and one of l or r has
changed in size by at most one element, as in insertion or deletion of
a single element.
-}
bATreeConstruct :: a -> ATreeF' a -> ATreeF' a -> ATreeF' a
bATreeConstruct v l r = 
        let ln = sizeATreeF l
            rn = sizeATreeF r
        in if ln + rn < 2 then nATreeConstruct v l r 
           else if rn > balancingWeight * ln then
                let (In (NodeATreeF _ _ rl rr)) = r
                    rln = sizeATreeF rl
                    rrn = sizeATreeF rr
                in if rln < rrn then singleRotationL v l r
                                else doubleRotationL v l r
            else if ln > balancingWeight * rn then
                let (In (NodeATreeF _ _ ll lr)) = l
                    lln = sizeATreeF ll
                    lrn = sizeATreeF lr
                in if lrn < lln then singleRotationR v l r
                                else doubleRotationR v l r
            else nATreeConstruct v l r

buildConcatPCoAlg :: a -> RCoalgebra (ConcatTreeInterim a (ATreeF' a)) (ATreeF' a, ATreeF' a)
buildConcatPCoAlg elem (In EmptyATreeF, right) = 
        InsertInterim elem (Left (In (Id right)))
buildConcatPCoAlg elem (left, In EmptyATreeF) =
        InsertInterim elem (Left (In (Id left)))
buildConcatPCoAlg elem (l@(In (NodeATreeF v1 n1 l1 r1)), r@(In (NodeATreeF v2 n2 l2 r2)))
        | balancingWeight * n1 < n2 = RebalanceInterim (Right (l, l2)) v2 (Left (In (Id r2)))
        | balancingWeight * n2 < n1 = RebalanceInterim (Left (In (Id l1))) v1 (Right (r1, r))
        | otherwise = Id (nATreeConstruct v1 l r)
