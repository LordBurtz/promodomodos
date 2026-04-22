module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import U05.Student

main :: IO ()
main = hspec $ stubCatch $ do
  let messi   = Player "Messi"    "Inter Miami" 10 LeftF  Forward
      suarez  = Player "Suarez"   "Inter Miami"  9 RightF Forward
      busq    = Player "Busquets" "Inter Miami"  5 RightF Midfielder
      alba    = Player "Alba"     "Inter Miami"  3 LeftF  Defender
      martinez= Player "Martinez" "Inter Miami"  1 RightF Goalkeeper
      benzema = Player "Benzema"  "Al-Ittihad"   9 RightF Forward

  describe "sameTeam" $ do
    it "empty is trivially True"  $ sameTeam [] `shouldBe` True
    it "single is True"           $ sameTeam [messi] `shouldBe` True
    it "same team"                $ sameTeam [messi, suarez, alba] `shouldBe` True
    it "mixed teams"              $ sameTeam [messi, benzema] `shouldBe` False

  describe "uniqueNumbers" $ do
    it "empty"               $ uniqueNumbers [] `shouldBe` True
    it "all different"       $ uniqueNumbers [messi, suarez, busq] `shouldBe` True
    it "duplicate 9"         $ uniqueNumbers [suarez, benzema] `shouldBe` False

  describe "coverPositions" $ do
    it "empty -> False"                 $ coverPositions [] `shouldBe` False
    it "all positions present"          $
      coverPositions [messi, busq, alba, martinez] `shouldBe` True
    it "missing goalkeeper"             $
      coverPositions [messi, busq, alba] `shouldBe` False
