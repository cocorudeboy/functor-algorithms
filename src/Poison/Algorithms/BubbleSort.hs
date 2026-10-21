module Poison.Algorithms.BubbleSort where

import Poison.Algorithms.Utils
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

bubbleSort list = cata reverseListAlg (ana reverseBubbleSortCoAlg list)

{- not sure how to append the value to the end of the list 
 - without it being re-evaluated in bubble sort
 -}
reverseBubbleSortCoAlg :: Ord a => ListF' a -> ListF a (ListF' a)
reverseBubbleSortCoAlg (In NilF) = NilF
reverseBubbleSortCoAlg (In list) = getLargestResult
        where getLargestResult = case cata getLargestAlg (In list) of 
                (Nothing, _) -> list
                (Just a , rest) -> ConsF a rest

{-- Get the largest element of a list and move it to the front of the list.
 -}
getLargestAlg :: Ord a => ListF a (Maybe a, ListF' a) -> (Maybe a, ListF' a)
getLargestAlg NilF = (Nothing, In NilF)
getLargestAlg (ConsF a (Nothing, ls)) = (Just a, ls)
getLargestAlg (ConsF cur (Just large, ls)) = 
        if large > cur then (Just large, In (ConsF cur ls))
        else (Just cur, In (ConsF large ls))
