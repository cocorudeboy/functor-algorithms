module Poison.Algorithms.DFS where

import Poison.Algorithms.Utils

import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.BranchBTreeF
import Poison.DataStructures.BranchRoseTreeF

-- MooTree preOrder, inOrder, postOrder
preOrderBranchBTreeAlg :: BranchBTreeF a (ListF' a) -> ListF' a
preOrderBranchBTreeAlg EmptyBranchBTreeF = In NilF
preOrderBranchBTreeAlg (BranchBTreeNodeF l a r) = 
        In (ConsF a (ana appendListCoAlg (l, r)))

inOrderBranchBTreeAlg :: BranchBTreeF a (ListF' a) -> ListF' a
inOrderBranchBTreeAlg EmptyBranchBTreeF = In NilF
inOrderBranchBTreeAlg (BranchBTreeNodeF l a r) = 
        ana appendListCoAlg (ana appendListCoAlg (l, In (ConsF a (In NilF))), r)

inOrderRAlg :: RAlgebra (BranchBTreeF a) (ListF' a)
inOrderRAlg EmptyBranchBTreeF = In NilF
inOrderRAlg (BranchBTreeNodeF (_, l) a (_, r)) =
        apo appendListCoRAlg (apo appendListCoRAlg (l, In (ConsF a (In NilF))), r)

postOrderBranchBTreeAlg :: BranchBTreeF a (ListF' a) -> ListF' a 
postOrderBranchBTreeAlg EmptyBranchBTreeF = In NilF
postOrderBranchBTreeAlg (BranchBTreeNodeF l a r) = 
        ana appendListCoAlg (ana appendListCoAlg (l, r), In (ConsF a (In NilF)))

-- RoseTree preOrder, postOrder, (inOrder not possible bc of list of nodes)
preOrderBranchRoseTreeAlg :: BranchRoseTreeF a (ListF' a) -> ListF' a
preOrderBranchRoseTreeAlg EmptyBranchRoseTreeF = In NilF
preOrderBranchRoseTreeAlg (BranchRoseTreeNodeF a list) =
        In (ConsF a (cata flattenListAlg list))

postOrderBranchRoseTreeAlg :: BranchRoseTreeF a (ListF' a) -> ListF' a
postOrderBranchRoseTreeAlg EmptyBranchRoseTreeF = In NilF
postOrderBranchRoseTreeAlg (BranchRoseTreeNodeF a list) = 
        ana appendListCoAlg (cata flattenListAlg list, In (ConsF a (In NilF)))

