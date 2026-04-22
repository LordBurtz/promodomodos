module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import Test.QuickCheck ( Testable(property) )
import Data.List (sort)
import qualified U02.Solution as S

main :: IO ()
main = hspec $ do
  describe "alleGleich" $ do
    it "returns True for three equal values"   $ S.alleGleich 1 1 1 `shouldBe` True
    it "returns False for differing values"    $ S.alleGleich 1 2 1 `shouldBe` False
    it "returns False when last differs"       $ S.alleGleich 1 1 2 `shouldBe` False

  describe "ungerade" $ do
    it "3 is odd"    $ S.ungerade 3 `shouldBe` True
    it "4 is even"   $ S.ungerade 4 `shouldBe` False
    it "0 is even"   $ S.ungerade 0 `shouldBe` False

  describe "ende" $ do
    it "last char of 'Haskell'"  $ S.ende "Haskell" `shouldBe` 'l'
    it "last char of 'x'"        $ S.ende "x"       `shouldBe` 'x'

  describe "rest" $ do
    it "drops first char"            $ S.rest "Haskell" `shouldBe` "askell"
    it "empty list stays empty"      $ S.rest ""        `shouldBe` ""

  describe "laenge" $ do
    it "empty"        $ S.laenge ""       `shouldBe` 0
    it "Haskell = 7"  $ S.laenge "Haskell" `shouldBe` 7
    it "matches length on random strings" $ property $
      \s -> S.laenge s == fromIntegral (length (s :: String))

  describe "vokale" $ do
    it "keeps only vowels"       $ S.vokale "Haskell" `shouldBe` "ae"
    it "keeps upper-case vowels" $ S.vokale "AEIOUxyz" `shouldBe` "AEIOU"
    it "empty stays empty"       $ S.vokale "" `shouldBe` ""

  describe "faktoren" $ do
    it "20 -> [1,2,4,5,10,20]" $ S.faktoren 20 `shouldBe` [1,2,4,5,10,20]
    it "1 -> [1]"              $ S.faktoren 1  `shouldBe` [1]
    it "7 prime -> [1,7]"      $ S.faktoren 7  `shouldBe` [1,7]

  describe "div8Rest4" $ do
    it "2..30 -> [4,12,20,28]" $ S.div8Rest4 2 30 `shouldBe` [4,12,20,28]
    it "empty range"           $ S.div8Rest4 5 3  `shouldBe` []

  describe "geradeZahlen2" $ do
    it "[1,4,7,8] -> [2,4,14,8]" $ S.geradeZahlen2 [1,4,7,8] `shouldBe` [2,4,14,8]
    it "empty"                   $ S.geradeZahlen2 []        `shouldBe` []

  describe "pytri" $ do
    let triples10 = S.pytri 10
    it "contains (5,4,3)"  $ (5,4,3) `elem` triples10 `shouldBe` True
    it "contains (10,8,6)" $ (10,8,6) `elem` triples10 `shouldBe` True
    it "all are pythagorean" $
      all (\(a,b,c) -> a*a == b*b + c*c) triples10 `shouldBe` True
    it "pytri 0 is empty" $ S.pytri 0 `shouldBe` []
