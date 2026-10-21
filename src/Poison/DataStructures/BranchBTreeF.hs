{-# LANGUAGE FlexibleInstances #-}

module Poison.DataStructures.BranchBTreeF where

import Poison.DataStructures.Fix

{- Have to have leaf node be empty for symmetry with ListF, Also gives possibility
 - of creating an empty tree
 - This is technically a branch labeled MooTree
 -}
data BranchBTreeF a r = EmptyBranchBTreeF | BranchBTreeNodeF r a r deriving (Eq, Show)

instance Functor(BranchBTreeF a) where
        fmap _ EmptyBranchBTreeF = EmptyBranchBTreeF 
        fmap f (BranchBTreeNodeF r1 a r2) = BranchBTreeNodeF (f r1) a (f r2)

type BranchBTreeF' a = Fix (BranchBTreeF a)

{-
instance Show a => Show (MooTreeF' a) where
        show (In (MooBranchF r1 a r2)) = "HMBranch" ++ " " ++ show r1 ++ " " ++ show a ++ " " ++ show r2
        show (In (MooLeafF a)) = "HMLeaf" ++ " " ++ show a 
        -}
