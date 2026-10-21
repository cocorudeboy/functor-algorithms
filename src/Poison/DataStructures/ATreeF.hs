module Poison.DataStructures.ATreeF where

import Poison.DataStructures.Fix

data ATreeF a r = EmptyATreeF | NodeATreeF a Int r r deriving (Eq, Show)

instance Functor (ATreeF a) where
        fmap _ EmptyATreeF = EmptyATreeF
        fmap f (NodeATreeF a n l r) = NodeATreeF a n (f l) (f r)

type ATreeF' a = Fix (ATreeF a)


