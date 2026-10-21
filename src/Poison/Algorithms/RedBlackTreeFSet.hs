module Poison.Algorithms.RedBlackTreeFSet where

import Poison.Algorithms.RedBlackTreeFUtils

import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.RedBlackTreeF


{- Implementation for member, insert, that allow 
 - for red-black trees to be used like a set with O(logn) operations
 - Insert and balance are seperated into a coalgebra and algebra --
 - Thinking/hoping that fusion property will not cause this to make the algebra less efficient
 -}

{- This is O(logn) because of laziness. Haskell will only recurse into the subtrees
 - it has to evaluate
 -}
memberPAlg :: Ord a => a -> RedBlackTreeF a Bool -> Bool
memberPAlg _ EmptyRedBlackTreeF = False
memberPAlg elem (RedBlackTreeNodeF _ left cur right) =
        case compare elem cur of
                EQ -> True
                LT -> left
                GT -> right

-- Wrapper for inserting an element
insertElemRBSet elem set = cata balanceRBAlg (ana insertUnbalancedSetCoAlg (Just elem, set))

{- Unbalanced insert into a red/black binary search tree
    this is O(n). need to implement paramorphism to make this
    O(logn)
 -}
insertUnbalancedSetCoAlg :: Ord a => (Maybe a, RedBlackTreeF' a) -> RedBlackTreeF a (Maybe a, RedBlackTreeF' a)
insertUnbalancedSetCoAlg (Nothing, In EmptyRedBlackTreeF) = EmptyRedBlackTreeF
insertUnbalancedSetCoAlg (Just elem, In EmptyRedBlackTreeF) = 
        RedBlackTreeNodeF Red (Nothing, In EmptyRedBlackTreeF) elem (Nothing, In EmptyRedBlackTreeF)
insertUnbalancedSetCoAlg (Nothing, In (RedBlackTreeNodeF color left cur right)) =
        RedBlackTreeNodeF color (Nothing, left) cur (Nothing, right)
insertUnbalancedSetCoAlg (Just elem, In (RedBlackTreeNodeF color left cur right)) 
        | elem < cur = RedBlackTreeNodeF color (Just elem, left) cur (Nothing, right)
        | elem > cur = RedBlackTreeNodeF color (Nothing, left) cur (Just elem, right)
        | otherwise = RedBlackTreeNodeF color (Nothing, left) cur (Nothing, right)

{- Take a list of elements and create a set from that list
 -}
listToSetAlg :: Ord a => ListF a (RedBlackTreeF' a) -> RedBlackTreeF' a
listToSetAlg NilF = In EmptyRedBlackTreeF
listToSetAlg (ConsF a as) = insertElemRBSet a as 
