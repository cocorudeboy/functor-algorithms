{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Poison.DataStructures.Fix where

import Data.Function.Memoize

-- Fixed point of a Functor
newtype Fix f = In (f (Fix f))

deriving instance (Eq (f (Fix f))) => Eq (Fix f)
deriving instance (Ord (f (Fix f))) => Ord (Fix f)
deriving instance (Show (f (Fix f))) => Show (Fix f)
deriving instance (Memoizable (f (Fix f))) => Memoizable (Fix f)

out :: Fix f -> f (Fix f)
out (In f) = f

        {-
Keeping ana and cata around with the intention of maybe writing code
to use them when the Left of Apo or the first argument of para are not
used -- maybe there is some increased space efficiency. However I'm
not sure if the comppiler already makes this optimization.
           -}
-- Catamorphism
type Algebra f a = f a -> a

cata :: (Functor f) => Algebra f a -> Fix f -> a
cata f = f . fmap (cata f) . out

-- Anamorphism
type Coalgebra f a = a -> f a

ana :: (Functor f) => Coalgebra f a -> a -> Fix f
ana f = In . fmap (ana f) . f

{-
     I will be moving forward with para/apomorphism
-}
-- Paramorphism
type RAlgebra f a = f (Fix f, a) -> a

para :: (Functor f) => RAlgebra f a -> Fix f -> a
para rAlg = rAlg . fmap fanout . out
        where fanout t = (t, para rAlg t)

-- Apomorphism
type RCoalgebra f a = a -> f (Either (Fix f) a)

apo :: Functor f => RCoalgebra f a -> a -> Fix f
apo rCoalg = In . fmap fanin . rCoalg
        where fanin = either id (apo rCoalg)
              --
