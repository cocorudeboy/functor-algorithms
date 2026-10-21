module Poison.Algorithms.FrequencyCount where

import Data.Char (toLower)

import Poison.Algorithms.RedBlackTreeFMap
import Poison.Algorithms.RedBlackTreeFSet
import Poison.Algorithms.Utils
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.RedBlackTreeF

{- 
 - 1. Unique
 - Given an array of integers, return an array with all duplicates removed.*
 - Examples:
 - [1, 2, 4, 4, 5, 6] --> [1, 2, 4, 5, 6]
 - [1, 1, 2, 2, 3, 3] --> [1, 2, 3]
 - [1, 2, 3, 1, 2] --> [1, 2, 3]
-}
unique :: Ord a => ListF' a -> ListF' a
unique list = cata setToListAlg (cata listToSetAlg list)

setToListAlg :: RedBlackTreeF a (ListF' a) -> ListF' a
setToListAlg EmptyRedBlackTreeF = In NilF
setToListAlg (RedBlackTreeNodeF _ left cur right) = 
        ana appendListCoAlg (ana appendListCoAlg (left, In (ConsF cur (In NilF))), right)

{-
 - 2. Word Count
 - Given an body of text, return a hash table of the frequency of each word.
 - Parameters
 - Input: text {String}
 - Output: {Hash Table}
 - Constraints
 - Capital and lower case versions of the same word should be counted is the same word.
 - Remove punctuations from all words.
 - Time: O(N)
 - Space: O(N)
 - Where N is the number of characters in the string.
 - Examples
 - 'The cat and the hat.' --> '{ the: 2, cat: 1, and: 1, hat: 1 }'`
 - 'As soon as possible.' --> '{ as: 2, soon: 1, possible: 1 }'`
 - 'It's a man, it's a plane, it's superman!' --> '{ its: 3, a: 2, man: 1, plane: 1, superman: 1 }'`

 -}

-- Using built in toLower function to avoid making Upper -> lower map
stringToLowerCaseAlg :: ListF Char (ListF' Char) -> ListF' Char
stringToLowerCaseAlg NilF = In NilF
stringToLowerCaseAlg (ConsF a as) = In (ConsF (toLower a) as)

-- Split by spaces
wCDelimiter :: Char
wCDelimiter = ' '

--- Just the chars in the examples
punctuationSet :: RedBlackTreeF' Char
punctuationSet = insertElemRBSet ',' (insertElemRBSet '\'' (insertElemRBSet '.' (insertElemRBSet '!' (In EmptyRedBlackTreeF))))

removeElementsPAlg :: Ord a => RedBlackTreeF' a -> ListF a (ListF' a) -> ListF' a
removeElementsPAlg _ NilF = In NilF
removeElementsPAlg elemsToRemove (ConsF a as) = 
        if cata (memberPAlg a) elemsToRemove then as else In (ConsF a as)

-- This algebra is the issue
splitListByDelimPAlg :: Eq a => a -> ListF a (ListF' (ListF' a)) -> ListF' (ListF' a)
splitListByDelimPAlg _ NilF = In NilF
splitListByDelimPAlg elem (ConsF cur (In NilF)) = In (ConsF (In (ConsF cur (In NilF))) (In NilF))
splitListByDelimPAlg elem (ConsF cur (In (ConsF b bs))) = 
        if elem == cur then In (ConsF (In NilF) (In (ConsF b bs)))
        else In (ConsF (In (ConsF cur b)) bs)
                
wordCountAlg :: ListF (ListF' Char) (RedBlackTreeF' (ListF' Char, Int)) -> RedBlackTreeF' (ListF' Char, Int)
wordCountAlg NilF = In EmptyRedBlackTreeF
wordCountAlg (ConsF a as) = case cata (lookUpPAlg a) as of
        Nothing -> insertElemRBMap (a, 1) as
        Just count -> insertElemRBMap (a, count + 1) as

wordCount :: ListF' Char -> RedBlackTreeF' (ListF' Char, Int)
wordCount list = cata wordCountAlg (cata (splitListByDelimPAlg wCDelimiter) (cata (removeElementsPAlg punctuationSet) (cata stringToLowerCaseAlg list)))

{-
- 3. RGB Set

- Given a string of characters where each character is either 'r', 'g', or 'b',
- determine the number of complete sets of 'rgb' that can be made with the
- characters.

- Parameters
- Input: str {String}
- Output: {Integer}

- Constraints
- Time: O(N)
- Space: O(1)

- Examples
-  `'rgbrgb' --> 2`
- `'rbgrbrgrgbgrrggbbbbrgrgrgrg' --> 7`
- `'bbrr' --> 0`
-}

rgbSet :: ListF' Char -> Maybe Int
rgbSet input = cata findLeastValueInTreeAlg (cata listToElemCountMapAlg input)

listToElemCountMapAlg :: Ord a => ListF a (RedBlackTreeF' (a, Int)) -> RedBlackTreeF' (a, Int)
listToElemCountMapAlg NilF = In EmptyRedBlackTreeF
listToElemCountMapAlg (ConsF a as) = case cata (lookUpPAlg a) as of
        Nothing -> insertElemRBMap (a, 1) as
        Just count -> insertElemRBMap (a, count + 1) as

findLeastValueInTreeAlg :: Ord b => RedBlackTreeF (a, b) (Maybe b) -> Maybe b
findLeastValueInTreeAlg EmptyRedBlackTreeF = Nothing
findLeastValueInTreeAlg (RedBlackTreeNodeF _ Nothing (_, val) Nothing) = Just val 
findLeastValueInTreeAlg (RedBlackTreeNodeF _ (Just left) (_, val) Nothing) =
        if val < left then Just val else Just left
findLeastValueInTreeAlg (RedBlackTreeNodeF _ Nothing (_, val) (Just right)) =
        if val < right then Just val else Just right
findLeastValueInTreeAlg (RedBlackTreeNodeF _ (Just left) (_, val) (Just right)) =
        if val < smallerChild then Just val else Just smallerChild
                where smallerChild = if left < right then left else right

{-
 - # 4. Missing Number

# Given range of 1 to N and an array of unique integers that are within that
# range, return the missing integers not found in the array

#  Parameters
#  Input: n {Integer}
#  Input: arr {Array of Integers}
#  Output: {Array of Integers}

#  Constraints
#  Time: O(N)
#  Space: O(N)

#  Examples
#  `4, [1, 4, 2] --> [3]`
#  `8, [4, 7, 1, 6] --> [2, 3, 5, 8]`
#  `6, [6, 4, 2, 1] --> [3, 5]`
 -}

missingNumber :: Int -> ListF' Int -> ListF' Int
missingNumber num list = cata (findMissingInListPAlg (cata listToSetAlg list)) (ana rangeToListCoAlg num)

{-
- need to make a list using coalgebra and then turn that list
- into a set using an algebra
-
- When you build something with a coAlgebra, you do not have access to
- the structure you are building, you only have access to one layer at
- a time.
-
- You also do not have the option of skipping a layer. n = ConsF n (n-1)
- There is no way to skip adding n to the list
-
- However, when you build something with an algebra, you can access
- what you have accumulated so far
-}
rangeToListCoAlg :: Int -> ListF Int Int
rangeToListCoAlg 0 = NilF
rangeToListCoAlg n = ConsF n (n - 1)

findMissingInListPAlg :: Ord a => RedBlackTreeF' a -> ListF a (ListF' a) -> ListF' a
findMissingInListPAlg _ NilF = In NilF
findMissingInListPAlg rangeSet (ConsF x xs) = 
        if cata (memberPAlg x) rangeSet then xs else In (ConsF x xs)

{-
 - # 5. Letter Sort

  Given a string of letters, return the letters in sorted order.

  Parameters
  Input: str {String}
  Output: {String}

  Constraints
  Time: O(N)
  Space: O(N)

  Examples
  `hello --> ehllo`
  `whiteboard --> abdehiortw`
  `one --> eno`
- SKIP:: answer involves array access by index, not sure if this will be a 
- feature of this language
-}

{-
 -# 6. Character Mode
 Given a string, find the most frequent occurring letter(s) in the string

 Parameters
 Input: str {String}
 Output: {String}

 Constraints
 If more than one letter is tied for the most frequent, return a string of all
 the letters in one string.

 Upper case characters should count as lower case, and do not include spaces
 ... as characters.

 Time: O(N) -> Going to nlogn because of set
 Space: O(N)

 Examples
 'hello' --> 'l'
 'A walk in the park' --> 'a'
 'noon' --> 'no'
 -}

characterMode :: ListF' Char -> ListF' Char
characterMode list = fst (cata letterCountToLargestStringAlg (cata listToElemCountMapAlg list))

letterCountToLargestStringAlg :: RedBlackTreeF (a, Int) (ListF' a, Int) -> (ListF' a, Int)
letterCountToLargestStringAlg EmptyRedBlackTreeF = (In NilF, 0)
letterCountToLargestStringAlg (RedBlackTreeNodeF _ (left, numLeft) (cur, curNum) (right, numRight)) = 
        case compare curNum numRight of
                EQ -> case compare curNum numLeft of 
                        EQ -> (ana appendListCoAlg (ana appendListCoAlg (left, In (ConsF cur (In NilF))), right), curNum)
                        LT -> (left, numLeft)
                        GT -> (In (ConsF cur right), curNum)
                LT -> case compare numRight numLeft of
                        EQ -> (ana appendListCoAlg (left, right), numRight)
                        LT -> (left, numLeft)
                        GT -> (right, numRight)
                GT -> case compare curNum numLeft of
                        EQ -> (ana appendListCoAlg (left, In (ConsF cur (In NilF))), curNum)
                        LT -> (left, numLeft)
                        GT -> (In (ConsF cur (In NilF)), curNum)


{- 
 -  7. Sort Digits

# Given an integer, soft the digits in ascending order and return the new integer.
# Ignore leading zeros.

# Parameters
# Input: num {Integer}
# Output: {Integer}

# Constraints
# Do not convert the integer into a string or other data type.

# Time: O(N) where N is the number of digits.
# Space: O(1)

# Examples
# 8970 --> 789
# 32445 --> 23445
# 10101 --> 111
- This has been the toughest push so far for the proposed framework. Should return to 
- this problem.
-}

sortDigits :: Int -> Int
sortDigits num = 
        getThird (cata (listDigitsToSortedNumPAlg (
                cata listToElemCountMapAlg (ana numToListDigitsCoAlg num)
                )) seedList)

getThird (_, _, c) = c

-- 789 -> [7, 8, 9]
numToListDigitsCoAlg :: Int -> ListF Int Int
numToListDigitsCoAlg 0 = NilF
numToListDigitsCoAlg n = ConsF (mod n 10) (floor (fromIntegral (div n 10)))

-- [10, 9, ..., 0]
seedList = cata reverseListAlg (ana rangeToListCoAlg 10)

--Have to store map, power and number as elements of the accumulator
-- List of digits to sorted digit
listDigitsToSortedNumPAlg :: 
        RedBlackTreeF' (Int, Int) -> 
        ListF Int (RedBlackTreeF' (Int, Int), Int, Int) -> 
        (RedBlackTreeF' (Int, Int), Int, Int)
listDigitsToSortedNumPAlg inputSet NilF = (inputSet, 0, 0)
listDigitsToSortedNumPAlg _ (ConsF a (set, power, num)) = 
        case cata (lookUpPAlg a) set of
                Nothing -> (set, power, num)
                Just count -> (set, nextPower, num + nextNum)
                        where (nextPower, nextNum) = getNextNumberAndPower a power count


--(digit from original nunmber, current power, number of occurences of digit in orig number) -> 
-- (the new power, the number generated from the amount of occurences of the original digit)
getNextNumberAndPower numToMultiply inputPower numOccurrences =
        cata (addPoweredNumberPAlg numToMultiply inputPower) (cata reverseListAlg (ana generateUnitListCoAlg numOccurrences))

        
{- This is a sort of frankenstien that arose from the problem
 - of taking in a number and having to generate another number by doing something
 - multiple times.
 - You cannot use a coAlgebra because the output is not recursive and
 - so you have to build a list where the contents of the list are not
 - even used and use an algebra to generate the desired number.
 - I also could have build a list where the elements are used as 
 - part of the computation --- in this case the powers to multiply by
 - but that also feels unnatural

 - The actual information in the list is never used here. You could hypothetically
 - construct a list with unit values?
 -}

addPoweredNumberPAlg :: Int -> Int -> ListF () (Int, Int) -> (Int, Int)
addPoweredNumberPAlg _ inputPower NilF = (inputPower, 0)
addPoweredNumberPAlg numToMultiply _ (ConsF _ as) = 
        let (curPower, curNum) = as in
                (curPower + 1, curNum + (numToMultiply * (10 ^ curPower)))

-- Generate a list full of units
generateUnitListCoAlg :: Int -> ListF () Int
generateUnitListCoAlg 0 =  NilF
generateUnitListCoAlg n = ConsF () (n-1)

{-
        # 8. Get Duplicates

        # Given an array of values, return only the values that have duplicates in the
        # array

        # Parameters
        # Input: arr {Array}
        # Output: {Array}

        # Constraints
        # Time: O(N)
        # Space: O(N)

        # Examples
        # [1, 2, 4, 2] --> [2]
        # [3, 2, 3, 2, 3, 3, 4] --> [3, 2]
        # [1, 2, 3, 4] --> []
-}

getDuplicates :: ListF' Int -> ListF' Int
getDuplicates list = cata getDuplicatesListFromMapAlg (cata listToElemCountMapAlg list)

getDuplicatesListFromMapAlg :: RedBlackTreeF (Int, Int) (ListF' Int) -> ListF' Int
getDuplicatesListFromMapAlg EmptyRedBlackTreeF = In NilF
getDuplicatesListFromMapAlg (RedBlackTreeNodeF _ l (k, v) r) = 
        case v > 1 of
          True -> ana appendListCoAlg (ana appendListCoAlg (l, In (ConsF k (In NilF))), r)
          False -> ana appendListCoAlg (l, r)

{-
 # 9. Anagram Pair

        # Given two strings, determine if the strings are anagrams of one another.

        # Two words are anagrams of one another if they contain the same letters.

        # Parameters
        # Input: str1 {String}
        # Input: str2 {String}
        # Output: {Boolean}

        # Constraints
        # With N as the length of the first string, and M as the length of the second string.
        # Time: O(N)
        # Space: O(N)

        # Examples
        # "cat", "act" --> true
        # "cat", "dog" --> false
        # "racecar", "aaccrres" --> false
-}

anagramPair :: ListF' Char -> ListF' Char -> Bool
anagramPair s1 s2 = (cata elemCountToInOrderListAlg (cata listToElemCountMapAlg s1)) == (cata elemCountToInOrderListAlg (cata listToElemCountMapAlg s2))

elemCountToInOrderListAlg :: Ord a => RedBlackTreeF (a, Int) (ListF' a) -> ListF' a
elemCountToInOrderListAlg EmptyRedBlackTreeF = In NilF
elemCountToInOrderListAlg (RedBlackTreeNodeF _ left cur right) = 
                ana appendListCoAlg (left, ana appendListCoAlg (currentList, right))
                        where   (key, value) = cur
                                currentList = ana (buildListOfValPCoAlg key) value

buildListOfValPCoAlg :: a -> Int -> ListF a Int
buildListOfValPCoAlg val 0 = NilF
buildListOfValPCoAlg val n = ConsF val (n - 1)

{-
        # 10. Anagram Palindrome

        # Given a string, determine if the string can be rearranged to form a palindrome.

        # A palindrome is a word that is the same as its reversed. For example: "racecar"
        # and "noon" are palindromes because they match their reversed version
        # respectively. On the other hand, "cat" is not a palindrome because "cat"
        # does not equal "tac".
        # Parameters
        # Input: str {String}
        # Output: {Boolean}

        # Constraints
        # Assume the string only contains lowercase letters and no spaces.
        # Time: O(N)
        # Space: O(1)

        # Examples
        # `"carrace" --> true ("carrace" can be rearranged to "racecar")`
        # `"cat" --> false`-}

anagramPalindrome :: ListF' Char -> Bool
anagramPalindrome string = snd (cata elemCountToPalindromeAlg (cata listToElemCountMapAlg string))

elemCountToPalindromeAlg :: RedBlackTreeF (a, Int) (Int, Bool) -> (Int, Bool)
elemCountToPalindromeAlg EmptyRedBlackTreeF = (0, True)
elemCountToPalindromeAlg (RedBlackTreeNodeF _ left cur right) = 
        if leftBool && rightBool && numOdd <= 1 then (numOdd, True) else (numOdd, False)
                where
                        (leftCount, leftBool) = left
                        (rightCount, rightBool) = right
                        numOdd = leftCount + rightCount + mod (snd cur) 2
        

