module Poison.Algorithms.DecreaseAndConquer where

import Poison.Algorithms.RedBlackTreeFSet
import Poison.Algorithms.Utils
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.RedBlackTreeF

{- These algos don't fit so well within the framework -}

{-
        # Number of Ones: Given a sorted bit array (values of either 0 or 1),
        # ... determine the number of 1's in the array.

        # Parameters
        # Input: arr (ints)
        # Output: int

        # Constraints
        # Time: O(logN)
        # Space: O(1)

        # Examples:
        # [0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1] --> 8
        # [0, 0, 0] --> 0
        # [0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1] --> 7
        # [1, 1, 1] --> 3
        NOTE: This algorithm cannot be done with this framework because arrays cannot be accessed by their index
        -}

{-
        # Closest value: Given a sorted array of integers, and a target value,
        # ... find the number in the array that is closest to the target.

        # Parameters
        # Input: arr (ints)
        # Input: target (int)
        # Output: int

        # Constraints
        # If there are two numbers tied for the closest value, return the lowest value.
        # Time: O(logN)
        # Space: O(1)

        # [1, 2, 3, 5, 5, 7, 9, 10, 11], 6 --> 5
        # [1, 2, 3], 8 --> 3
        # [-2, -1, 0], -5 --> -2
        For this, we will put the items into a set because in the current framework, lists are split in O(n) time.
        -}

closestValue :: Int -> ListF' Int -> Maybe Int
closestValue target list = case (cata (closestValuePAlg target) (closestValueInject list)) of
                             Nothing -> Nothing
                             Just (_, closestValue) -> Just closestValue

closestValueInject :: ListF' Int -> RedBlackTreeF' Int
closestValueInject list = cata listToSetAlg list

-- This should be log n because of lazyness
closestValuePAlg :: Int -> RedBlackTreeF Int (Maybe (Int, Int)) -> Maybe (Int, Int)
closestValuePAlg target EmptyRedBlackTreeF = Nothing
closestValuePAlg target (RedBlackTreeNodeF _ left cur right) = 
        let currentDistance = abs (cur - target) in
            case compare target cur of 
              EQ -> Just (0, cur)
              LT -> case left of 
                      Nothing -> Just (currentDistance, cur)
                      Just (shortestDistance, closestNumber) -> 
                              if shortestDistance == currentDistance
                                 then Just (shortestDistance, min closestNumber cur)
                              else if shortestDistance < currentDistance 
                                 then Just (shortestDistance, closestNumber)
                                 else Just (currentDistance, cur)
              GT -> case right of 
                      Nothing -> Just (currentDistance, cur)
                      Just (shortestDistance, closestNumber) ->
                              if shortestDistance == currentDistance
                                 then Just (shortestDistance, min closestNumber cur)
                              else if shortestDistance < currentDistance 
                                 then Just (shortestDistance, closestNumber)
                                 else Just (currentDistance, cur)

{-
        # Square Root: Given an positive integer, find the square root.

        # Parameters
        # Input: value (int)
        # Output: float

        # Constraints
        # Do not use a native built in method.
        # Ensure the result is accurate to 6 decimal places (0.000001)
        # Time: O(logN)
        # Space: O(1)

        # Examples:
        # 4 --> 2.0
        # 98 --> 9.899495
        NOTE: This question requires a while loop where you split the range
        in half while low is less than high. I'm not sure how to make a while
        loop in the current framwork
        While loops seem like the correct thing when your input is a number
        and you are finding a number. I dont think in practice these algorithms
        have to be done iteratively.
        If they do, maybe some third control structure could be added where
        you continue an operation until a certain condition is met.
        This is the same issue encountered in the frequency count problem
        "sort digits"
-}

{-
        # Greater Values: Given an sorted array of integers,
        # ... and a target value return the number of values greater the target.

        # Parameters
        # Input: arr (ints)
        # Input: target {Integer} Output: {Integer}

        # Constraints
        # Time: O(logN)
        # Space: O(1)

        # Examples:
        # [1, 2, 3, 5, 5, 7, 9, 10, 11], 5 --> 4
        # [1, 2, 3], 4 --> 0
        # [1, 10, 22, 59, 67, 72, 100], 13 --> 5

        NOTE: This algorithm is essentially equivalent to the first
-}
