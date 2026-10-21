module Poison.DataStructures.RedBlackTreeF where

import Poison.DataStructures.Fix


{- Red black trees are binary search trees with certain invariants
 - that allow the tree to be balanced
 -
 - All empty nodes are considered black, so the empty constructor
 - does not need a color field 
 -
 - Invariants:
 - 1) No red node has a red child
 - 2) Every path from the root to an empty node contains the same number of black nodes
 -}

data NodeColor = Red | Black deriving (Eq, Show)

data RedBlackTreeF a r = EmptyRedBlackTreeF | RedBlackTreeNodeF NodeColor r a r deriving (Eq, Show)

instance Functor (RedBlackTreeF a) where
        fmap _ EmptyRedBlackTreeF = EmptyRedBlackTreeF
        fmap f (RedBlackTreeNodeF color r1 a r2) = 
                RedBlackTreeNodeF color (f r1) a (f r2)

type RedBlackTreeF' a = Fix (RedBlackTreeF a)
