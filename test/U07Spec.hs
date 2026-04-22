module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import Test.QuickCheck ( Testable(property) )
import U07.Student

main :: IO ()
main = hspec $ stubCatch $ do
  describe "elem' / elem''" $ do
    it "present"   $ elem'  3 [1,2,3 :: Int] `shouldBe` True
    it "absent"    $ elem'' 9 [1,2,3 :: Int] `shouldBe` False
    it "empty"     $ elem'  1 ([] :: [Int])  `shouldBe` False
    it "matches Prelude elem" $ property $
      \x xs -> elem' (x :: Int) xs == elem x xs

  describe "all' / all''" $ do
    it "all even true"  $ all' even [2,4,6 :: Int] `shouldBe` True
    it "all even false" $ all'' even [2,4,5 :: Int] `shouldBe` False
    it "empty true"     $ all' (const False) ([] :: [Int]) `shouldBe` True

  describe "reverse' / reverse''" $ do
    it "reverse' [1,2,3]"   $ reverse'  [1,2,3 :: Int] `shouldBe` [3,2,1]
    it "reverse'' empty"    $ reverse'' ([] :: [Int])  `shouldBe` []
    it "matches reverse"    $ property $
      \xs -> reverse' (xs :: [Int]) == reverse xs

  describe "takeWhile'" $ do
    it "example"            $ takeWhile' (<3) [1,2,3,4,1 :: Int] `shouldBe` [1,2]
    it "none match"         $ takeWhile' (<0) [1,2,3 :: Int]   `shouldBe` []
    it "all match"          $ takeWhile' (<10) [1,2,3 :: Int]  `shouldBe` [1,2,3]

  describe "chain (Collatz)" $ do
    it "chain 1"  $ chain (1 :: Integer) `shouldBe` [1]
    it "chain 13" $ chain (13 :: Integer) `shouldBe` [13,40,20,10,5,16,8,4,2,1]
    it "chain 6"  $ chain (6 :: Integer)  `shouldBe` [6,3,10,5,16,8,4,2,1]
