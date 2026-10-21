module Poison.Algorithms.InsertionSort where

import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

insertElementCoAlg :: Ord a => (Maybe a, ListF' a) -> ListF a (Maybe a, ListF' a)
insertElementCoAlg (Nothing, _) = NilF
insertElementCoAlg (Just elem, In NilF) = ConsF elem (Nothing, In NilF)
insertElementCoAlg (Just elem, In (ConsF a tail)) = 
        if a < elem then ConsF a (Just elem, tail)
        else ConsF elem (Just a, tail)

insertionSortAlg :: Ord a => ListF a (ListF' a) -> ListF' a
insertionSortAlg NilF = In NilF
insertionSortAlg (ConsF a as) = ana insertElementCoAlg (Just a, as)
