module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import Test.QuickCheck ( Testable(property) )
import Data.List (sort)
import U02.Student

main :: IO ()
main = hspec $ stubCatch $ do
  describe "alleGleich" $ do
    it "returns True for three equal values"   $ alleGleich 1 1 1 `shouldBe` True
    it "returns False for differing values"    $ alleGleich 1 2 1 `shouldBe` False
    it "returns False when last differs"       $ alleGleich 1 1 2 `shouldBe` False

  describe "ungerade" $ do
    it "3 is odd"    $ ungerade 3 `shouldBe` True
    it "4 is even"   $ ungerade 4 `shouldBe` False
    it "0 is even"   $ ungerade 0 `shouldBe` False

  describe "ende" $ do
    it "last char of 'Haskell'"  $ ende "Haskell" `shouldBe` 'l'
    it "last char of 'x'"        $ ende "x"       `shouldBe` 'x'

  describe "rest" $ do
    it "drops first char"            $ rest "Haskell" `shouldBe` "askell"
    it "empty list stays empty"      $ rest ""        `shouldBe` ""

  describe "laenge" $ do
    it "empty"        $ laenge ""       `shouldBe` 0
    it "Haskell = 7"  $ laenge "Haskell" `shouldBe` 7
    it "matches length on random strings" $ property $
      \s -> laenge s == fromIntegral (length (s :: String))

  describe "vokale" $ do
    it "keeps only vowels"       $ vokale "Haskell" `shouldBe` "ae"
    it "keeps upper-case vowels" $ vokale "AEIOUxyz" `shouldBe` "AEIOU"
    it "empty stays empty"       $ vokale "" `shouldBe` ""

  describe "faktoren" $ do
    it "20 -> [1,2,4,5,10,20]" $ faktoren 20 `shouldBe` [1,2,4,5,10,20]
    it "1 -> [1]"              $ faktoren 1  `shouldBe` [1]
    it "7 prime -> [1,7]"      $ faktoren 7  `shouldBe` [1,7]

  describe "div8Rest4" $ do
    it "2..30 -> [4,12,20,28]" $ div8Rest4 2 30 `shouldBe` [4,12,20,28]
    it "empty range"           $ div8Rest4 5 3  `shouldBe` []

  describe "geradeZahlen2" $ do
    it "[1,4,7,8] -> [2,4,14,8]" $ geradeZahlen2 [1,4,7,8] `shouldBe` [2,4,14,8]
    it "empty"                   $ geradeZahlen2 []        `shouldBe` []

  describe "pytri" $ do
    let triples10 = pytri 10
    it "contains (5,4,3)"  $ (5,4,3) `elem` triples10 `shouldBe` True
    it "contains (10,8,6)" $ (10,8,6) `elem` triples10 `shouldBe` True
    it "all are pythagorean" $
      all (\(a,b,c) -> a*a == b*b + c*c) triples10 `shouldBe` True
    it "pytri 0 is empty" $ pytri 0 `shouldBe` []
