module Poison.DataStructures.ConcatTreeInterim where

import Poison.DataStructures.Fix

data ConcatTreeInterim a tree r = EmptyInterim 
                                | InsertInterim a r 
                                | RebalanceInterim r a r
                                | Id tree deriving (Eq, Show)

instance Functor (ConcatTreeInterim a tree) where
        fmap _ EmptyInterim = EmptyInterim
        fmap _ (Id tree) = Id tree
        fmap f (InsertInterim a r) = InsertInterim a (f r)
        fmap f (RebalanceInterim r1 a r2) = RebalanceInterim (f r1) a (f r2) 

type ConcatTreeInterim' a tree =  Fix (ConcatTreeInterim a tree)
