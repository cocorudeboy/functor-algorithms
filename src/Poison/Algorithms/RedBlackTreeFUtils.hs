module Poison.Algorithms.RedBlackTreeFUtils where


import Poison.Algorithms.Utils
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.RedBlackTreeF

{-
 - Alegebra to take an unbalanced red black tree and balance it
 - Taken from Chris Okasaki:
fun balance (B,T (R,T (R,a,x,b),y,c),z,d) = T (R,T (B,a,x,b),y,J (B,c,z,d))
| balance (B,T (R,a,x,T (R,b,y,c)),z,d) = T (R,T (B,a,x,b),y,T (B,c,z,d))
| balance (B,a,x,T (R,T (R,b,y,c),z,d)) = T (R,T (B,a,x,b),y,T (B,c,z,d))
| balance (B,a,x,T (R,b,yJ (R,c,z,d))) = T (R,T (B,a,x,b),y,T (B,c,z,d))
| balance body = T body
-}
balanceRBAlg :: RedBlackTreeF a (RedBlackTreeF' a) -> RedBlackTreeF' a
balanceRBAlg (RedBlackTreeNodeF Black (In (RedBlackTreeNodeF Red (In (RedBlackTreeNodeF Red a x b)) y c)) z d) =
        In (RedBlackTreeNodeF Red (In (RedBlackTreeNodeF Black a x b)) y (In (RedBlackTreeNodeF Black c z d))) 
balanceRBAlg (RedBlackTreeNodeF Black (In (RedBlackTreeNodeF Red a x (In (RedBlackTreeNodeF Red b y c)))) z d) =
        In (RedBlackTreeNodeF Red (In (RedBlackTreeNodeF Black a x b)) y (In (RedBlackTreeNodeF Black c z d))) 
balanceRBAlg (RedBlackTreeNodeF Black a x (In (RedBlackTreeNodeF Red (In (RedBlackTreeNodeF Red b y c)) z d))) = 
        In (RedBlackTreeNodeF Red (In (RedBlackTreeNodeF Black a x b)) y (In (RedBlackTreeNodeF Black c z d))) 
balanceRBAlg (RedBlackTreeNodeF Black a x (In (RedBlackTreeNodeF Red b y (In (RedBlackTreeNodeF Red c z d))))) =
        In (RedBlackTreeNodeF Red (In (RedBlackTreeNodeF Black a x b)) y (In (RedBlackTreeNodeF Black c z d))) 
balanceRBAlg body = In body

joinTwoRedBlackTrees :: RedBlackTreeF' a -> RedBlackTreeF' a -> RedBlackTreeF' a
joinTwoRedBlackTrees tree1 tree2 = tree1

--preorder I think this is actually n2 because append is n
redBlackTreeToListAlg :: RedBlackTreeF a (ListF' a) -> ListF' a
redBlackTreeToListAlg EmptyRedBlackTreeF = In NilF
redBlackTreeToListAlg (RedBlackTreeNodeF _ l a r) = In (ConsF a (ana appendListCoAlg (l, r)))

-- takes a sorted list and returns a red black tree
--listToRedBlackTreeCoAlg :: ListF' a -> RedBlackTreeF a (ListF' a)
--listToRedBlackTreeCoAlg In NilF = 
