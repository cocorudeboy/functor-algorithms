{-# LANGUAGE FlexibleInstances #-}

module Poison.DataStructures.LeafBTreeF where

import Poison.DataStructures.Fix

{- This is a leaf labeled Moo Tree -}
data LeafBTreeF a r = EmptyLeafBTreeF | LeafBTreeLeafF a | LeafBTreeNodeF r r deriving (Eq, Show)

instance Functor(LeafBTreeF a) where
        fmap _ EmptyLeafBTreeF = EmptyLeafBTreeF
        fmap _ (LeafBTreeLeafF a) = LeafBTreeLeafF a
        fmap f (LeafBTreeNodeF l r) = LeafBTreeNodeF (f l) (f r)

type LeafTreeF' a = Fix (LeafBTreeF a)
