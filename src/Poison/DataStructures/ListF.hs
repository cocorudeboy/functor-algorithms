{-# language TemplateHaskell, GADTs #-}
{-# LANGUAGE FlexibleInstances #-}

module Poison.DataStructures.ListF where

import Data.Function.Memoize

import Poison.DataStructures.Fix

data ListF a r = NilF | ConsF a r deriving (Eq, Ord, Show)

$(deriveMemoizable ''ListF)

instance Functor (ListF a) where
        fmap _ NilF = NilF
        fmap f (ConsF a r) = ConsF a (f r)

type ListF' a = Fix (ListF a)

{-
instance Show a => Show (ListF' a) where
        show (In (ConsF b r)) = "Cons" ++ " " ++ show b ++ " " ++ show r
        show (In NilF) = "Nil"
        -}
