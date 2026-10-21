{-# LANGUAGE FlexibleContexts #-}

-- delete later. This will not be used. Have to implement a different tree type to get O(m + n) joins.
module Poison.DataStructures.OneTwoDigit where

import Poison.DataStructures.ListF
import Poison.DataStructures.Fix
import Poison.DataStructures.RedBlackTreeF

data OneTwoDigit a = One a (RedBlackTreeF' a) 
                   | Two a (RedBlackTreeF' a) a (RedBlackTreeF' a)
                   deriving (Eq, Show)

-- This seems to take linear time. I think maybe in the implementation
incrTreeCoAlg :: (Maybe (OneTwoDigit a), ListF' (OneTwoDigit a))
              -> ListF (OneTwoDigit a) (Maybe (OneTwoDigit a), ListF' (OneTwoDigit a))
incrTreeCoAlg (Nothing, In NilF) =
        NilF
incrTreeCoAlg (Nothing, In (ConsF a as)) =
        ConsF a (Nothing, as)
incrTreeCoAlg (Just (One a t), In NilF) =
        ConsF (One a t) (Nothing, In NilF)
incrTreeCoAlg (Just (One a1 t1), In (ConsF (One a2 t2) as)) =
        ConsF (Two a1 t1 a2 t2) (Nothing, as)
incrTreeCoAlg (Just (One a1 t1), In (ConsF (Two a2 t2 a3 t3) as)) = 
        ConsF (One a1 t1) (Just (One a2 (In (RedBlackTreeNodeF Black t2 a3 t3))), as)

        {-
incrTreePAlg :: OneTwoDigit a -> ListF (OneTwoDigit a) (ListF' (OneTwoDigit a)) -> ListF' (OneTwoDigit a)
incrTreePAlg (One a t) NilF = In (ConsF (One a t) (In NilF))
incrTreePAlg (One a1 t1) (ConsF (One a2 t2) as) = In (ConsF (Two a1 t1 a2 t2) as)
incrTreePAlg
-}

link :: RedBlackTreeF' a -> OneTwoDigit a -> RedBlackTreeF' a
link l (One a t) = In (RedBlackTreeNodeF Black l a t)
link l (Two a1 t1 a2 t2) = In (RedBlackTreeNodeF Black (In (RedBlackTreeNodeF Red l a1 t1)) a2 t2)

foldRF :: (a -> b -> b) -> b -> Fix (ListF a) -> b
foldRF f n = cata alg 
        where alg NilF = n
              alg (ConsF x xs) = f x xs

foldLF :: (b -> a -> b) -> b -> Fix (ListF a)  -> b
foldLF f z xs = foldRF step id xs z
        where step x g a = g (f a x)

linkAll :: ListF' (OneTwoDigit a) -> RedBlackTreeF' a
linkAll = foldLF link (In EmptyRedBlackTreeF)

addToDigitList :: a -> ListF' (OneTwoDigit a) -> ListF' (OneTwoDigit a)
addToDigitList a ps = ana incrTreeCoAlg (Just (One a (In EmptyRedBlackTreeF)), ps)

ascListToTree :: ListF' a -> RedBlackTreeF' a
ascListToTree = linkAll . foldRF addToDigitList (In NilF)

        {-
                incr
incr (One a t) [ ]
incr (One a1 t1 ) (One a2 t2 : ps)
incr (One a1 t1 ) (Two a2 t2 a3 t3 : ps)
Digit a ! [ Digit a ] ! [ Digit a ]
::
=
[ One a t ]
Two a1 t1 a2 t2 : ps
One a1 t1 : incr (One a2 (N B t2 a3 t3 )) ps -}
