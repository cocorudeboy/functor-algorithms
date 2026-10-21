module Poison.Algorithms.RedBlackTreeFMap where

import Poison.Algorithms.RedBlackTreeFUtils

import Poison.DataStructures.Fix
import Poison.DataStructures.RedBlackTreeF

{- Implementation for Map using Red-Black trees with O(logn) operations
 -
 -}
insertElemRBMap elem map = cata balanceRBAlg (ana insertUnbalancedMapCoAlg (Just elem, map) )

 -- Wrapper for insert 
insertUnbalancedMapCoAlg :: Ord a => (Maybe (a, b), RedBlackTreeF' (a, b)) -> RedBlackTreeF (a, b) (Maybe (a, b), RedBlackTreeF' (a, b))
insertUnbalancedMapCoAlg (Nothing, In EmptyRedBlackTreeF) = EmptyRedBlackTreeF
insertUnbalancedMapCoAlg (Just elem, In EmptyRedBlackTreeF) =
        RedBlackTreeNodeF Red (Nothing, In EmptyRedBlackTreeF) elem (Nothing, In EmptyRedBlackTreeF)
insertUnbalancedMapCoAlg (Nothing, In (RedBlackTreeNodeF color left cur right)) =
        RedBlackTreeNodeF color (Nothing, left) cur (Nothing, right)
insertUnbalancedMapCoAlg (Just elem, In (RedBlackTreeNodeF color left cur right)) =
        let elemKey = fst elem
            curKey = fst cur
        in case compare elemKey curKey of
                EQ -> RedBlackTreeNodeF color (Nothing, left) elem (Nothing, right)
                LT -> RedBlackTreeNodeF color (Just elem, left) cur (Nothing, right)
                GT -> RedBlackTreeNodeF color (Nothing, left) cur (Just elem, right)

{- This algebra is O(logn) because of lazy evaluation. Haskell will only evaluate
 - left if less than or right if greater than.
 -}
lookUpPAlg :: Ord a => a -> RedBlackTreeF (a, b) (Maybe b) -> Maybe b
lookUpPAlg elem (RedBlackTreeNodeF _ left cur right) =
        let (key, value) = cur
        in case compare elem key of
                EQ -> Just value
                LT -> left
                GT -> right
lookUpPAlg elem EmptyRedBlackTreeF = Nothing
