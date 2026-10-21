module Poison.Algorithms.DevUtils where

-- Keep functions here used for debugging/not used in code
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

prettyPrintListF :: Show a => ListF' a -> String
prettyPrintListF list = cata prettyPrintListFAlg list

prettyPrintListFAlg :: Show a => ListF a String -> String
prettyPrintListFAlg NilF = "/"
prettyPrintListFAlg (ConsF a as) = "/" ++ show a ++ as
