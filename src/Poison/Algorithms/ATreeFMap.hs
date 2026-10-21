module Poison.Algorithms.ATreeFMap where

import Poison.Algorithms.ATreeFUtils
import Poison.DataStructures.ATreeF
import Poison.DataStructures.ConcatTreeInterim
import Poison.DataStructures.UnionTreeInterim
import Poison.DataStructures.Fix

lookUpATreeFMapPAlg :: Ord a => a -> RAlgebra (ATreeF (a, b)) (Maybe b)
lookUpATreeFMapPAlg _ EmptyATreeF = Nothing
lookUpATreeFMapPAlg elem (NodeATreeF (a, b) _ (_, left) (_, right)) =
        case compare elem a of
          EQ -> Just b
          LT -> left
          GT -> right

insertATreeFMapPAlg :: Ord a => (a, b) -> RAlgebra (ATreeF (a, b)) (ATreeF' (a, b))
insertATreeFMapPAlg elem EmptyATreeF = In (NodeATreeF elem 1 (In EmptyATreeF) (In EmptyATreeF))
insertATreeFMapPAlg elem (NodeATreeF cur _ (prevLeft, left) (prevRight, right))
        | elemKey < curKey = bATreeConstruct cur left prevRight
        | elemKey > curKey = bATreeConstruct cur prevLeft right
        | otherwise = nATreeConstruct elem prevLeft prevRight
                where
                        (elemKey, _) = elem
                        (curKey, _) = cur

deleteATreeFMapPAlg :: Ord a => a -> RAlgebra (ATreeF (a, b)) (ATreeF' (a, b))
deleteATreeFMapPAlg _ EmptyATreeF = In EmptyATreeF
deleteATreeFMapPAlg elemKey (NodeATreeF cur _ (prevLeft, left) (prevRight, right))
        | elemKey < curKey = bATreeConstruct cur left prevRight
        | elemKey > curKey = bATreeConstruct cur prevLeft right
        | otherwise = makeTreeWithoutHead prevLeft prevRight
                where 
                        (curKey, _) = cur

concatMapAlg :: Ord a => RAlgebra (ConcatTreeInterim (a, b) (ATreeF' (a, b))) (ATreeF' (a, b))
concatMapAlg EmptyInterim = In EmptyATreeF
concatMapAlg (Id tree) = tree
concatMapAlg (InsertInterim (a, b) (prevTree, tree)) =
        para (insertATreeFMapPAlg (a, b)) tree
concatMapAlg (RebalanceInterim (prevLeft, left) cur (prevRight, right)) =
        bATreeConstruct cur left right

concat3Map :: Ord a => (a, b) -> ATreeF' (a, b) -> ATreeF' (a, b) -> ATreeF' (a, b)
concat3Map v l r = para concatMapAlg (apo (buildConcatPCoAlg v) (l, r))

splitLtMapPAlg :: Ord a => a -> RAlgebra (ATreeF (a, b)) (ATreeF' (a, b))
splitLtMapPAlg elem EmptyATreeF = In EmptyATreeF
splitLtMapPAlg elem (NodeATreeF cur _ (prevLeft, left) (prevRight, right))
        | elem < curKey = left
        | elem > curKey = concat3Map cur prevLeft right
        | otherwise = prevLeft
                where
                        (curKey, _) = cur

-- return a tree with all elements greater than elem
splitGtMapPAlg :: Ord a => a -> RAlgebra (ATreeF (a, b)) (ATreeF' (a, b))
splitGtMapPAlg elem EmptyATreeF = In EmptyATreeF
splitGtMapPAlg elem (NodeATreeF cur _ (prevLeft, left) (prevRight, right))
        | elem > curKey = right
        | elem < curKey = concat3Map cur left prevRight
        | otherwise = prevRight
                where
                        (curKey, _) = cur

buildUnionATreeFMapCoAlg :: Ord a => 
        RCoalgebra (UnionTreeInterim (a, b) (ATreeF' (a, b))) (ATreeF' (a, b), ATreeF' (a, b))
buildUnionATreeFMapCoAlg (In EmptyATreeF, tree2) =
        UnionId tree2
buildUnionATreeFMapCoAlg (tree1, In EmptyATreeF) =
        UnionId tree1
buildUnionATreeFMapCoAlg (tree1, In (NodeATreeF (curLKey, curLValue) _ leftR rightR)) =
        ConcatUnionOp (curLKey, curLValue) (Right (lSplit, leftR)) (Right (rSplit, rightR))
                where
                        lSplit = para (splitLtMapPAlg curLKey) tree1
                        rSplit = para (splitGtMapPAlg curLKey) tree1

unionMapAlg :: Ord a => RAlgebra (UnionTreeInterim (a, b) (ATreeF' (a, b))) (ATreeF' (a,b))
unionMapAlg EmptyUnionInterim = In EmptyATreeF
unionMapAlg (UnionId tree) = tree
unionMapAlg (ConcatUnionOp cur (prevLeft, left) (prevRight, right)) = concat3Map cur left right

unionMap :: Ord a => ATreeF' (a, b) -> ATreeF' (a, b) -> ATreeF' (a, b)
unionMap map1 map2 = para unionMapAlg (apo buildUnionATreeFMapCoAlg (map1, map2))


