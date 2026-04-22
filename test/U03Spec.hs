module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import Test.QuickCheck ( Testable(property) )
import U03.Student

main :: IO ()
main = hspec $ stubCatch $ do
  describe "note" $ do
    it "100 -> 1 sehr gut"         $ note 100 `shouldBe` (1, "sehr gut")
    it "75 -> 2 gut (boundary)"    $ note 75  `shouldBe` (2, "gut")
    it "63 -> 3 befriedigend"      $ note 63  `shouldBe` (3, "befriedigend")
    it "50 -> 4 ausreichend"       $ note 50  `shouldBe` (4, "ausreichend")
    it "49 -> 5 nicht ausreichend" $ note 49  `shouldBe` (5, "nicht ausreichend")
    it "0 -> 5 nicht ausreichend"  $ note 0   `shouldBe` (5, "nicht ausreichend")

  describe "tax" $ do
    it "below 10k is tax-free"    $ tax 10000 `shouldBe` 0
    it "25000 -> 1500"            $ tax 25000 `shouldBe` 1500
    it "80000 -> 13000"           $ tax 80000 `shouldBe` 13000

  describe "length' and length''" $ do
    it "empty = 0"           $ length'  ([] :: [Int]) `shouldBe` 0
    it "[1,2,3,4] = 4"       $ length'  [1,2,3,4 :: Int] `shouldBe` 4
    it "tail-rec: empty = 0" $ length'' ([] :: [Int]) `shouldBe` 0
    it "tail-rec: [1..5]"    $ length'' [1..5 :: Int] `shouldBe` 5
    it "matches Prelude length" $ property $
      \xs -> length' (xs :: [Int]) == fromIntegral (length xs)
          && length'' xs == fromIntegral (length xs)

  describe "reverse' and reverse''" $ do
    it "reverse' empty"     $ reverse'  ([] :: [Int]) `shouldBe` []
    it "reverse' [1..3]"    $ reverse'  [1,2,3 :: Int] `shouldBe` [3,2,1]
    it "reverse'' [9,12,18]" $ reverse'' [9,12,18 :: Int] `shouldBe` [18,12,9]
    it "reverse' . reverse' = id" $ property $
      \xs -> reverse' (reverse' (xs :: [Int])) == xs

  describe "append' and append''" $ do
    it "append' [9] [12,18]"   $ append'  [9 :: Int] [12,18] `shouldBe` [9,12,18]
    it "append'' [9] [12,18]"  $ append'' [9 :: Int] [12,18] `shouldBe` [9,12,18]
    it "append' [] ys = ys"    $ append'  ([] :: [Int]) [1,2] `shouldBe` [1,2]
    it "append' matches ++"    $ property $
      \xs ys -> append' (xs :: [Int]) ys == xs ++ ys

  describe "take' and take''" $ do
    it "take' 2 [9,12,18]"  $ take'  2 [9,12,18 :: Int] `shouldBe` [9,12]
    it "take'' 2 [9,12,18]" $ take'' 2 [9,12,18 :: Int] `shouldBe` [9,12]
    it "take' 0 xs"         $ take'  0 [1,2,3 :: Int] `shouldBe` []
    it "take' 10 [1,2]"     $ take'  10 [1,2 :: Int] `shouldBe` [1,2]
    it "take' negative"     $ take'  (-1) [1,2 :: Int] `shouldBe` []
