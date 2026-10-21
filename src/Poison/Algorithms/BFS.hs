module Poison.Algorithms.BFS where

import Poison.Algorithms.Utils

import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.BranchBTreeF
import Poison.DataStructures.BranchRoseTreeF

{-
 - Level order traversal for BranchMooTrees
 -}
levelOrderBranchBTreeAlg :: BranchBTreeF a (ListF' (ListF' a)) -> ListF' (ListF' a)
levelOrderBranchBTreeAlg EmptyBranchBTreeF = In NilF
levelOrderBranchBTreeAlg (BranchBTreeNodeF l a r) = In (ConsF (In (ConsF a (In NilF))) (ana (longZipPCoAlg appendListBinOp) (l, r)))

{-
 - Level order traversal for RoseTrees
 -}
levelOrderBranchRoseTreeAlg :: BranchRoseTreeF a (ListF' (ListF' a)) -> ListF' (ListF' a)
levelOrderBranchRoseTreeAlg EmptyBranchRoseTreeF = In NilF
levelOrderBranchRoseTreeAlg (BranchRoseTreeNodeF a list) = In (ConsF (In (ConsF a (In NilF))) (cata zipAppendAlg list))

zipAppendAlg :: ListF (ListF' (ListF' a)) (ListF' (ListF' a)) -> ListF' (ListF' a)
zipAppendAlg (ConsF a as) = ana (longZipPCoAlg appendListBinOp) (a, as)
zipAppendAlg NilF = In NilF

longZipPCoAlg :: (a -> a -> a) -> (ListF' a, ListF' a) -> ListF a (ListF' a, ListF' a)
longZipPCoAlg op (In (ConsF a as), In (ConsF b bs)) = ConsF (op a b) (as, bs)
longZipPCoAlg op (In NilF, In (ConsF b bs)) = ConsF b (In NilF, bs)
longZipPCoAlg op (In (ConsF a as), In NilF) = ConsF a (as, In NilF)
longZipPCoAlg op (In NilF, In NilF) = NilF

