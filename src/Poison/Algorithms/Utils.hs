module Poison.Algorithms.Utils where

import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.RedBlackTreeF

binOpToPair :: a -> b -> (a, b)
binOpToPair a b = (a, b)

{- Zip needs a binary operator to work. Appending two lists is currently implemented as an anamorphism. Therefore have to make an anamorphism a binary operator.

binOpCoAlg :: (Functor f) => Coalgebra f (a, b) -> a -> b -> Fix f
binOpCoAlg coAlg a b = ana coAlg (a, b)
-}
appendListBinOp :: ListF' a -> ListF' a -> ListF' a
appendListBinOp a b = ana appendListCoAlg (a, b)

{- Append two lists a + b
-}
appendListCoAlg :: (ListF' a, ListF' a) -> ListF a (ListF' a, ListF' a)
appendListCoAlg (In (ConsF a as), listb) = ConsF a (as, listb)
appendListCoAlg (In NilF, In (ConsF b bs)) = ConsF b (In NilF, bs)
appendListCoAlg (In NilF, In NilF) = NilF

{- Flatten a 2D list of lists into a 1D list
 - [1, [2, 3, 4, 5], 6] -> [1, 2, 3, 4, 5, 6]
 -}
flattenListAlg :: ListF (ListF' a) (ListF' a) -> ListF' a
flattenListAlg NilF = In NilF
flattenListAlg (ConsF a b) = ana appendListCoAlg (a, b)

{-reverse a list -}
reverseListAlg :: ListF a (ListF' a) -> ListF' a
reverseListAlg NilF = In NilF
reverseListAlg (ConsF a as) = ana appendListCoAlg (as, In (ConsF a (In NilF)))

{- merge two sorted lists into one sorted list -}
mergeTwoListsCoAlg :: Ord a => (ListF' a, ListF' a) -> ListF a (ListF' a, ListF' a)
mergeTwoListsCoAlg (In NilF, In NilF) = NilF
mergeTwoListsCoAlg (In NilF, In (ConsF b bs)) = ConsF b (In NilF, bs)
mergeTwoListsCoAlg (In (ConsF a as), In NilF) = ConsF a (as, In NilF) 
mergeTwoListsCoAlg (In (ConsF a as), In (ConsF b bs)) =  
        if a > b then ConsF b (In (ConsF a as), bs)
        else ConsF a (as, In (ConsF b bs))

sumListRAlg :: RAlgebra (ListF Int) Int
sumListRAlg NilF = 0
sumListRAlg (ConsF a (_, as)) = a + as

appendListCoRAlg :: RCoalgebra (ListF a) (ListF' a, ListF' a)
appendListCoRAlg (In NilF, In NilF) = NilF
appendListCoRAlg (In NilF, In (ConsF a restRight)) = ConsF a (Left restRight)
appendListCoRAlg (In (ConsF a as), rightList) = ConsF a (Right (as, rightList))
