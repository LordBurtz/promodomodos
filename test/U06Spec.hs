module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import Test.QuickCheck ( Testable(property) )
import U06.Student

main :: IO ()
main = hspec $ stubCatch $ do
  let mario = Astronaut "Mario" Crewmate Tot ["Rettet Peach"] Rot
      wario = Astronaut "Mario" Impostor Lebendig ["Hilf Bowser"] Rot
      luigi = Astronaut "Luigi" Crewmate Lebendig [] Gelb

  describe "Astronaut Eq/Show" $ do
    it "Eq by username+farbe" $ (mario == wario) `shouldBe` True
    it "Eq differs"           $ (mario == luigi) `shouldBe` False
    it "Show: name:farbe"     $ show mario `shouldBe` "Mario:Rot"

  describe "istCrewmate / istImpostor / istLebendig / istTot" $ do
    it "istCrewmate mario"  $ istCrewmate mario `shouldBe` True
    it "istImpostor mario"  $ istImpostor mario `shouldBe` False
    it "istImpostor wario"  $ istImpostor wario `shouldBe` True
    it "istTot mario"       $ istTot mario `shouldBe` True
    it "istLebendig wario"  $ istLebendig wario `shouldBe` True

  let ml1234 = L 1 (L 2 (L 3 (L 4 E))) :: ML Integer
      ml56   = L 5 (L 6 E)
  describe "ML list" $ do
    it "myHead"            $ myHead ml1234 `shouldBe` 1
    it "myString"          $ myString ml1234 `shouldBe` "1, 2, 3, 4"
    it "myString empty"    $ myString (E :: ML Integer) `shouldBe` ""
    it "myString single"   $ myString (L 7 E :: ML Integer) `shouldBe` "7"
    it "myAppend"          $ myString (myAppend ml1234 ml56) `shouldBe` "1, 2, 3, 4, 5, 6"
    it "myAdd equal len"   $ myString (myAdd ml56 ml56) `shouldBe` "10, 12"
    it "myAdd truncates"   $ myString (myAdd ml1234 ml56) `shouldBe` "6, 8"
    it "myLess lexicographic"   $ myLess ml1234 ml56 `shouldBe` True
    it "myLess empty<non-empty" $ myLess (E :: ML Integer) ml1234 `shouldBe` True
    it "myLess equal not less"  $ myLess ml1234 ml1234 `shouldBe` False

  describe "length' / length''" $ do
    it "length' empty"          $ length' ([] :: [Int]) `shouldBe` 0
    it "length' [1..5]"         $ length' [1..5 :: Int] `shouldBe` 5
    it "length'' matches length" $ property $
      \xs -> length'' (xs :: [Int]) == length xs

  describe "any' / any''" $ do
    it "any' even [1,3,4]"  $ any' even [1,3,4 :: Int] `shouldBe` True
    it "any' even [1,3,5]"  $ any' even [1,3,5 :: Int] `shouldBe` False
    it "any'' empty"        $ any'' even ([] :: [Int]) `shouldBe` False

  describe "maximum' / maximum''" $ do
    it "maximum' [3,1,4,1,5,9,2,6]" $ maximum' [3,1,4,1,5,9,2,6 :: Int] `shouldBe` 9
    it "maximum'' singleton"        $ maximum'' [42 :: Int] `shouldBe` 42

  describe "unzip' / unzip''" $ do
    it "unzip' example" $ unzip' [(1,'a'),(2,'b'),(3,'c')] `shouldBe` ([1,2,3],"abc")
    it "unzip'' empty"  $ unzip'' ([] :: [(Int,Char)]) `shouldBe` ([], [])
