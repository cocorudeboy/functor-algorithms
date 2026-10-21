{-# LANGUAGE FlexibleInstances #-}

module Poison.DataStructures.BranchRoseTreeF where

import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

{-
 - This version of a rose tree has no data in the leaves. This is to make it symmetrical with
 - the list data type which typically has no data in the Nil element.
 -}
data BranchRoseTreeF a r = EmptyBranchRoseTreeF | BranchRoseTreeNodeF a (ListF' r) deriving (Eq, Show)

instance Functor (BranchRoseTreeF a) where
        fmap _ EmptyBranchRoseTreeF = EmptyBranchRoseTreeF
        fmap f (BranchRoseTreeNodeF a ns) = BranchRoseTreeNodeF a (cata (mapAlgList f) ns)

mapAlgList :: (a -> b) -> ListF a (ListF' b) -> ListF' b
mapAlgList _ NilF = In NilF 
mapAlgList f (ConsF a r) = In (ConsF (f a) r)

type BranchRoseTreeF' a = Fix (BranchRoseTreeF a)

{--
instance Show a => Show (BranchRoseTreeF' a) where
        show (In (BranchRoseTreeNodeF a ns)) = "RoseBranch" ++ " " ++ show a ++ " " ++ show ns
        show (In (EmptyBranchRoseTreeF a)) = "RoseLeaf"
        -}
