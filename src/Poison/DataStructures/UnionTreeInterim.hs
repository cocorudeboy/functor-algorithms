module Poison.DataStructures.UnionTreeInterim where

import Poison.DataStructures.Fix

data UnionTreeInterim a tree r = EmptyUnionInterim 
                               | ConcatUnionOp a r r 
                               | UnionId tree deriving (Eq, Show)

instance Functor (UnionTreeInterim a tree) where
        fmap _ EmptyUnionInterim = EmptyUnionInterim
        fmap _ (UnionId tree) = UnionId tree
        fmap f (ConcatUnionOp a r1 r2) = ConcatUnionOp a (f r1) (f r2)

type UnionTreeInterim' a tree r = Fix (UnionTreeInterim a tree)
