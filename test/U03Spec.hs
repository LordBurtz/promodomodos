module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import Test.QuickCheck ( Testable(property) )
import qualified U03.Student as S

main :: IO ()
main = hspec $ stubCatch $ do
  describe "note" $ do
    it "100 -> 1 sehr gut"         $ S.note 100 `shouldBe` (1, "sehr gut")
    it "75 -> 2 gut (boundary)"    $ S.note 75  `shouldBe` (2, "gut")
    it "63 -> 3 befriedigend"      $ S.note 63  `shouldBe` (3, "befriedigend")
    it "50 -> 4 ausreichend"       $ S.note 50  `shouldBe` (4, "ausreichend")
    it "49 -> 5 nicht ausreichend" $ S.note 49  `shouldBe` (5, "nicht ausreichend")
    it "0 -> 5 nicht ausreichend"  $ S.note 0   `shouldBe` (5, "nicht ausreichend")

  describe "tax" $ do
    it "below 10k is tax-free"    $ S.tax 10000 `shouldBe` 0
    it "25000 -> 1500"            $ S.tax 25000 `shouldBe` 1500
    it "80000 -> 13000"           $ S.tax 80000 `shouldBe` 13000

  describe "length' and length''" $ do
    it "empty = 0"           $ S.length'  ([] :: [Int]) `shouldBe` 0
    it "[1,2,3,4] = 4"       $ S.length'  [1,2,3,4 :: Int] `shouldBe` 4
    it "tail-rec: empty = 0" $ S.length'' ([] :: [Int]) `shouldBe` 0
    it "tail-rec: [1..5]"    $ S.length'' [1..5 :: Int] `shouldBe` 5
    it "matches Prelude length" $ property $
      \xs -> S.length' (xs :: [Int]) == fromIntegral (length xs)
          && S.length'' xs == fromIntegral (length xs)

  describe "reverse' and reverse''" $ do
    it "reverse' empty"     $ S.reverse'  ([] :: [Int]) `shouldBe` []
    it "reverse' [1..3]"    $ S.reverse'  [1,2,3 :: Int] `shouldBe` [3,2,1]
    it "reverse'' [9,12,18]" $ S.reverse'' [9,12,18 :: Int] `shouldBe` [18,12,9]
    it "reverse' . reverse' = id" $ property $
      \xs -> S.reverse' (S.reverse' (xs :: [Int])) == xs

  describe "append' and append''" $ do
    it "append' [9] [12,18]"   $ S.append'  [9 :: Int] [12,18] `shouldBe` [9,12,18]
    it "append'' [9] [12,18]"  $ S.append'' [9 :: Int] [12,18] `shouldBe` [9,12,18]
    it "append' [] ys = ys"    $ S.append'  ([] :: [Int]) [1,2] `shouldBe` [1,2]
    it "append' matches ++"    $ property $
      \xs ys -> S.append' (xs :: [Int]) ys == xs ++ ys

  describe "take' and take''" $ do
    it "take' 2 [9,12,18]"  $ S.take'  2 [9,12,18 :: Int] `shouldBe` [9,12]
    it "take'' 2 [9,12,18]" $ S.take'' 2 [9,12,18 :: Int] `shouldBe` [9,12]
    it "take' 0 xs"         $ S.take'  0 [1,2,3 :: Int] `shouldBe` []
    it "take' 10 [1,2]"     $ S.take'  10 [1,2 :: Int] `shouldBe` [1,2]
    it "take' negative"     $ S.take'  (-1) [1,2 :: Int] `shouldBe` []
