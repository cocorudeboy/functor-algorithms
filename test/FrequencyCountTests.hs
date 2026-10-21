module FrequencyCountTests where

import Poison.Algorithms.FrequencyCount
import Poison.DataStructures.Fix
import Poison.DataStructures.ListF
import Poison.DataStructures.RedBlackTreeF

import Test.Tasty.HUnit (assertEqual, testCase)

{- 1. Unique -}

uniqueTestList1 = In (ConsF 1 (In (ConsF 2 (In (ConsF 4 (In (ConsF 4 (In (ConsF 5 (In (ConsF 6 (In NilF))))))))))))

uniqueExpectedResult1 = In (ConsF 1 (In (ConsF 2 (In (ConsF 4 (In (ConsF 5 (In (ConsF 6(In NilF))))))))))

uniqueAsExpected1 = testCase "unique algorithm working as expected for first list" (
        assertEqual [] uniqueExpectedResult1 (unique uniqueTestList1))

uniqueTestList2 = In (ConsF 1 (In (ConsF 1 (In (ConsF 2 (In (ConsF 2 (In (ConsF 3 (In (ConsF 3 (In NilF))))))))))))

uniqueExpectedResult2 = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In NilF))))))

uniqueAsExpected2 = testCase "unique algorithm working as expected for second list" (
        assertEqual [] uniqueExpectedResult2 (unique uniqueTestList2))

uniqueTestList3 = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In (ConsF 1 (In (ConsF 2 (In NilF))))))))))

uniqueExpectedResult3 = In (ConsF 1 (In (ConsF 2 (In (ConsF 3 (In NilF))))))

uniqueAsExpected3 = testCase "unique algorithm working as expected for third list" (
        assertEqual [] uniqueExpectedResult3 (unique uniqueTestList3))

{- 2.Fequency Count -}

-- The cat and the hat.
sentence1 :: ListF' Char
sentence1 = In (ConsF 'T' (In (ConsF 'h' (In (ConsF 'e' (In (ConsF ' ' (In (ConsF 'c' (In (ConsF 'a' (In (ConsF 't' (In (ConsF ' ' (In (ConsF 'a' (In (ConsF 'n' (In (ConsF 'd' (In (ConsF ' ' (In (ConsF 't' (In (ConsF 'h' (In (ConsF 'e' (In (ConsF ' ' (In (ConsF 'h' (In (ConsF 'a' (In (ConsF 't' (In (ConsF '.' (In NilF))))))))))))))))))))))))))))))))))))))))

expectedResultSentence1 :: RedBlackTreeF' (ListF' Char, Int)
expectedResultSentence1 = In (RedBlackTreeNodeF Red (In (RedBlackTreeNodeF Red (In EmptyRedBlackTreeF) (In (ConsF 'a' (In (ConsF 'n' (In (ConsF 'd' (In NilF)))))),1) (In (RedBlackTreeNodeF Red (In EmptyRedBlackTreeF) (In (ConsF 'c' (In (ConsF 'a' (In (ConsF 't' (In NilF)))))),1) (In EmptyRedBlackTreeF))))) (In (ConsF 'h' (In (ConsF 'a' (In (ConsF 't' (In NilF)))))),1) (In (RedBlackTreeNodeF Red (In EmptyRedBlackTreeF) (In (ConsF 't' (In (ConsF 'h' (In (ConsF 'e' (In NilF)))))),2) (In EmptyRedBlackTreeF))))

wordCountAsExpectedSentence1 = testCase "word count working as expected for first test sentence" (
        assertEqual [] expectedResultSentence1 (wordCount sentence1))

-- It's a man, it's a plane, 
sentence2 :: ListF' Char
sentence2 = In (ConsF 'I' (In (ConsF 't' (In (ConsF '\'' (In (ConsF 's' (In (ConsF ' ' (In (ConsF 'a' (In (ConsF ' ' (In (ConsF 'm' (In (ConsF 'a' (In (ConsF 'n' (In (ConsF ',' (In (ConsF ' ' (In (ConsF 'i' (In (ConsF 't' (In (ConsF '\'' (In (ConsF 's' (In (ConsF ' ' (In (ConsF 'a' (In (ConsF ' ' (In (ConsF 'p' (In (ConsF 'l' (In (ConsF 'a' (In (ConsF 'n' (In (ConsF 'e' (In (ConsF ',' (In NilF))))))))))))))))))))))))))))))))))))))))))))))))))

expectedResultSentence2 :: RedBlackTreeF' (ListF' Char, Int)
expectedResultSentence2 = In (RedBlackTreeNodeF Red (In (RedBlackTreeNodeF Red (In EmptyRedBlackTreeF) (In (ConsF 'a' (In NilF)),2) (In (RedBlackTreeNodeF Red (In EmptyRedBlackTreeF) (In (ConsF 'i' (In (ConsF 't' (In (ConsF 's' (In NilF)))))),2) (In (RedBlackTreeNodeF Red (In EmptyRedBlackTreeF) (In (ConsF 'm' (In (ConsF 'a' (In (ConsF 'n' (In NilF)))))),1) (In EmptyRedBlackTreeF))))))) (In (ConsF 'p' (In (ConsF 'l' (In (ConsF 'a' (In (ConsF 'n' (In (ConsF 'e' (In NilF)))))))))),1) (In EmptyRedBlackTreeF))

wordCountAsExpectedSentence2 = testCase "word count working as expected for second test sentence" (
        assertEqual [] expectedResultSentence2 (wordCount sentence2))

{- 3. RGB Set -}


-- rgbrgb
inputRGB1 :: ListF' Char
inputRGB1 = In (ConsF 'r' (In (ConsF 'g' (In (ConsF 'b' (In (ConsF 'r' (In (ConsF 'g' (In (ConsF 'b' (In NilF))))))))))))

expectedResultRGB1 :: Maybe Int
expectedResultRGB1 = Just 2

rgbSetAsExpected1 = testCase "rgb set working for first input" (
        assertEqual [] expectedResultRGB1 (rgbSet inputRGB1))

--rbgrbrgrgbgrrggbbbbrgrgrgrg
inputRGB2 :: ListF' Char
inputRGB2 = In (ConsF 'r' (In (ConsF 'b' (In (ConsF 'g' (In (ConsF 'r' (In (ConsF 'b' (In (ConsF 'r' (In (ConsF 'g' (In (ConsF 'r' (In (ConsF 'g' (In (ConsF 'b' (In (ConsF 'g' (In (ConsF 'r' (In (ConsF 'r' (In (ConsF 'g' (In (ConsF 'g' (In (ConsF 'b' (In (ConsF 'b' (In (ConsF 'b' (In (ConsF 'b' (In (ConsF 'r' (In (ConsF 'g' (In (ConsF 'r' (In (ConsF 'g' (In (ConsF 'r' (In (ConsF 'g' (In (ConsF 'r' (In (ConsF 'g' (In NilF))))))))))))))))))))))))))))))))))))))))))))))))))))))

expectedResultRBG2 :: Maybe Int
expectedResultRBG2 = Just 7

rgbSetAsExpected2 = testCase "rgb set working for second input" (
        assertEqual [] expectedResultRBG2 (rgbSet inputRGB2))

{- 4. Missing Number -}
--  `4, [1, 4, 2] --> [3]`
missingNumberRange1 = 4
missingNumberList1 = In (ConsF 1 (In (ConsF 4 (In (ConsF 2 (In NilF))))))
missingNumberExpected1 = In (ConsF 3 (In NilF))

missingNumberAsExpected1 = testCase "missing number working for first input" (
        assertEqual [] missingNumberExpected1 (missingNumber missingNumberRange1 missingNumberList1))

--  `8, [4, 7, 1, 6] --> [2, 3, 5, 8]`
missingNumberRange2 = 8
missingNumberList2 = In (ConsF 4 (In (ConsF 7 (In (ConsF 1 (In (ConsF 6 (In NilF))))))))
missingNumberExpected2 = In (ConsF 8 (In (ConsF 5 (In (ConsF 3 (In (ConsF 2 (In NilF))))))))

missingNumberAsExpected2 = testCase "missing number working for second input" (
        assertEqual [] missingNumberExpected2 (missingNumber missingNumberRange2 missingNumberList2))

{- 6. Character Mode -}
--'hello' --> 'l'
-- 'A walk in the park' --> 'a'
-- 'noon' --> 'no'

characterModeInput1 = In (ConsF 'h' (In (ConsF 'e' (In (ConsF 'l' (In (ConsF 'l' (In (ConsF 'o' (In NilF))))))))))

characterModeExpectedResult1 = In (ConsF 'l' (In NilF))

characterModeAsExpected1 = testCase "character mode as expected for first input" (
        assertEqual [] characterModeExpectedResult1 (characterMode characterModeInput1))


characterModeInput2 = In (ConsF 'n' (In (ConsF 'o' (In (ConsF 'o' (In (ConsF 'n' (In NilF))))))))

characterModeExpectedResult2 = In (ConsF 'n' (In (ConsF 'o' (In NilF))))

characterModeAsExpected2 = testCase "character mode as expected for second input" (
        assertEqual [] characterModeExpectedResult2 (characterMode characterModeInput2))

{- 7. Sort Digits -}
-- 8970 -> 789
-- 32445 -> 23445
sortDigitsInput1 = 8970
sortDigitsExpected1 = 789
sortDigitsAsExpected1 = testCase "sort digits as expected for first input" (
        assertEqual [] sortDigitsExpected1 (sortDigits sortDigitsInput1))

sortDigitsInput2 = 32445
sortDigitsExpected2 = 23445
sortDigitsAsExpected2 = testCase "sort digits as expected for second input" (
        assertEqual [] sortDigitsExpected2 (sortDigits sortDigitsInput2))

{- 8. Get duplicates -}
-- [1, 2, 4, 2] -> [2]
-- [3, 2, 3, 2, 3, 3, 4] -> [3]

getDuplicatesInput1 = In (ConsF 1 (In (ConsF 2 (In (ConsF 4 (In (ConsF 2 (In NilF))))))))
getDuplicatesExpected1 = In (ConsF 2 (In NilF))

getDuplicatesAsExpected1 = testCase "get duplicates as expected for first input" (
        assertEqual [] getDuplicatesExpected1 (getDuplicates getDuplicatesInput1))



getDuplicatesInput2 = In (ConsF 3 (In (ConsF 2 (In (ConsF 3 (In (ConsF 2 (In (ConsF 3 (In (ConsF 3 (In (ConsF 4 (In NilF))))))))))))))
getDuplicatesExpected2 = In (ConsF 2 (In (ConsF 3 (In NilF))))

getDuplicatesAsExpected2 = testCase "get duplicates as expected for second input" (
        assertEqual [] getDuplicatesExpected2 (getDuplicates getDuplicatesInput2))

{- 9. Anagram Pair-}
-- "cat", "act" -> true
-- "racecar", "aaccrres" -> false

anagramPairInput1_1 = In (ConsF 'c' (In (ConsF 'a' (In (ConsF 't' (In NilF))))))
anagramPairInput1_2 = In (ConsF 'a' (In (ConsF 'c' (In (ConsF 't' (In NilF))))))

anagramPairExpected1 = True

anagramPairAsExpected1 = testCase "anagram pair as expected for first input" (
        assertEqual [] anagramPairExpected1 (anagramPair anagramPairInput1_1 anagramPairInput1_2))


anagramPairInput2_1 = In (ConsF 'r' (In (ConsF 'a' (In (ConsF 'c' (In (ConsF 'e' (In (ConsF 'c' (In (ConsF 'a' (In (ConsF 'r' (In NilF))))))))))))))
anagramPairInput2_2 = In (ConsF 'a' (In (ConsF 'a' (In (ConsF 'c' (In (ConsF 'c' (In (ConsF 'r' (In (ConsF 'r' (In (ConsF 'e' (In (ConsF 's' (In NilF))))))))))))))))

anagramPairExpected2 = False

anagramPairAsExpected2 = testCase "anagram pair as expected for first input" (
        assertEqual [] anagramPairExpected2 (anagramPair anagramPairInput2_1 anagramPairInput2_2))

{- 10. Anagram Palindrome-}
-- carrace -> true
-- cat -> false

anagramPalindromeInput1 = In (ConsF 'c' (In (ConsF 'a' (In (ConsF 'r' (In (ConsF 'r' (In (ConsF 'a' (In (ConsF 'c' (In (ConsF 'e' (In NilF))))))))))))))

anagramPalindromeExpectedResult1 = True

anagramPalindromAsExpected1 = testCase "anagram palindrom as expected for first input" (
        assertEqual [] anagramPalindromeExpectedResult1 (anagramPalindrome anagramPalindromeInput1))

anagramPalindromeInput2 = In (ConsF 'c' (In (ConsF 'a' (In (ConsF 't'(In NilF))))))

anagramPalindromeExpectedResult2 = False

anagramPalindromeAsExpected2 = testCase "anagram palindrom as expected for second input" (
        assertEqual [] anagramPalindromeExpectedResult2 (anagramPalindrome anagramPalindromeInput2))

