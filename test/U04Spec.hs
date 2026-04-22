module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import Test.QuickCheck ( Testable(property) )
import Data.List (sort)
import qualified U04.Student as S

main :: IO ()
main = hspec $ stubCatch $ do
  describe "isPalindrome" $ do
    it "empty is palindrome"      $ S.isPalindrome ""       `shouldBe` True
    it "single char"              $ S.isPalindrome "x"      `shouldBe` True
    it "'otto'"                   $ S.isPalindrome "otto"   `shouldBe` True
    it "'anna'"                   $ S.isPalindrome "anna"   `shouldBe` True
    it "'hello' is not"           $ S.isPalindrome "hello"  `shouldBe` False
    it "reversed == original"     $ property $
      \s -> S.isPalindrome (s ++ reverse s)

  describe "sieve" $ do
    it "sieve 2 = [2]"                $ S.sieve 2  `shouldBe` [2]
    it "sieve 12 = first primes"      $ S.sieve 12 `shouldBe` [2,3,5,7,11]
    it "sieve 30"                     $ S.sieve 30 `shouldBe` [2,3,5,7,11,13,17,19,23,29]
    it "sieve' on [2..20]"            $ S.sieve' [2..20] `shouldBe` [2,3,5,7,11,13,17,19]

  describe "quicksort" $ do
    it "empty"                   $ S.quicksort []               `shouldBe` []
    it "singleton"               $ S.quicksort [7]              `shouldBe` [7]
    it "example from PDF"        $ S.quicksort [15,1,30,16,10,18,3] `shouldBe` [1,3,10,15,16,18,30]
    it "already sorted"          $ S.quicksort [1,2,3,4]        `shouldBe` [1,2,3,4]
    it "matches Data.List.sort"  $ property $
      \xs -> S.quicksort xs == sort (xs :: [Integer])
