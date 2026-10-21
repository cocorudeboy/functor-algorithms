{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module Poison.Algorithms.Memo where

import Data.Function.Memoize

import Poison.DataStructures.Fix


-- I think these are essentially the same in terms of 
-- efficiency
-- memoize any hylo
memoHylo :: (Functor f, Memoizable a) => Coalgebra f a -> Algebra f b -> (a -> b)
memoHylo coAlg alg = h where h = memoize (alg . fmap h . coAlg)

{-
-- This is should be the same as the above, the cases that cannot be
-- memoized are the ones where apo produces a Left and operations of
-- para on the first argument, which are what separates it from a hylo
-}
-- memoize any para after apo
memoParaApo :: (Functor f, Memoizable a) => 
        RCoalgebra f a -> RAlgebra f b -> a -> b
memoParaApo rCoalg rAlg = h
  where h = memoize $
          rAlg . fmap k . rCoalg
          where k = \case Left t -> (t, para rAlg t)
                          Right a -> (apo rCoalg a, h a)

