module Poison.Algorithms.HelperMethodRecursion where

import Poison.Algorithms.Utils
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF

        {-
        # 2a. Print each item in a list in order
        #
        # Input: lst {List}
        # Output: {None}
        #
        # Example: print_list([1,2,3]) =>
        #           1
        #           2
        #           3
        #
        -}
idList = cata idListAlg

idListAlg :: ListF a (ListF' a) -> ListF' a
idListAlg NilF = In NilF
idListAlg (ConsF a as) = In (ConsF a as)

        {-
        #
        # 2b. Print each item in a list backwards
        #
        # Input:   lst {List}
        # Output:  {None}
        #
        # Example: print_reverse([1,2,3]) =>
        #          3
        #          2
        #          1
        #
        -}

reverseList = cata reverseListAlg2

reverseListAlg2 :: ListF a (ListF' a) -> ListF' a
reverseListAlg2 NilF = In NilF
reverseListAlg2 (ConsF a as) = ana appendListCoAlg (as, In (ConsF a (In NilF)))

        {-
        # 2c. Reverse a string
        #
        # Input:    str {String}
        # Output:   {String}
        #
        # Example: reverse_string('hello') => 'olleh'
        #
        NOTE: This essentially the same as reversing a list as above
        -}

        {-
        # 2d. Given a list of integers, create a list of two-item lists
        #
        # Input:    {List}
        # Output:   {List}
        #
        # Example: list_pairs([1, 2, 3, 4, 5, 6]) => [[1,2], [3,4], [5,6]]
        # Example: list_pairs([1, 2, 3, 4, 5]) => [[1,2], [3,4], [5, None]]
        -}

listPairs :: ListF' a -> ListF' (ListF' a)
listPairs list = snd (cata listPairsAlg list)

listPairsAlg :: ListF a (Int, ListF' (ListF' a)) -> (Int, ListF' (ListF' a))
listPairsAlg NilF = (0, In NilF)
listPairsAlg (ConsF a (num, In NilF)) = (num + 1, In (ConsF (In (ConsF a (In NilF))) (In NilF)))
listPairsAlg (ConsF a (num, In (ConsF x xs))) = 
        if even num then (num + 1, In (ConsF (In (ConsF a (In NilF))) (In (ConsF x xs))))
        else (num + 1, In (ConsF (In (ConsF a x)) xs))

        {-
        #
        # 2e. Flatten a nested list
        #
        # Input:    {List}
        # Output:   {List}
        #
        # Example: flatten([1, [2, 3, [4]], 5, [[6]]]) => [1, 2, 3, 4, 5, 6]
        #
        NOTE: I believe in haskell, you cannot have list elements with different amounts of nesting.
        This is an implementation for a 2D list
        -}

flatten :: ListF' (ListF' a) -> ListF' a
flatten = cata flattenListAlg

        {-
        # 2f. Given a base and an exponent, create a function to find the power
        #
        # Input:    base {Integer}
        # Input:    exponent {Integer}
        # Output:   {Integer}
        #
        # Example: power(3, 4) => 81
        NOTE: This is another example of using a number as a base for recursion. Currently
        there is no means for this in the framework.
        -}

        {-
        #
        # 2g. Merge two sorted lists
        #
        # Input:    lst1 {List}
        # Input:    lst2 {List}
        # Output:   {List}
        #
        # Example: merge([1, 4, 7], [2, 3, 6, 9]) => [1, 2, 3, 4, 6, 7, 9]
        #
        -}

merge :: Ord a => ListF' a -> ListF' a -> ListF' a 
merge list1 list2 = ana mergeSortedListsCoAlg (list1, list2)

mergeSortedListsCoAlg :: Ord a => (ListF' a, ListF' a) -> ListF a (ListF' a, ListF' a)
mergeSortedListsCoAlg (In NilF, In NilF) = NilF
mergeSortedListsCoAlg (In (ConsF a as), In NilF) = ConsF a (as, In NilF)
mergeSortedListsCoAlg (In NilF, In (ConsF b bs)) = ConsF b (In NilF, bs)
mergeSortedListsCoAlg (In (ConsF a as), In (ConsF b bs)) = 
        if a < b then ConsF a (as, In (ConsF b bs))
                 else ConsF b (In (ConsF a as), bs)
