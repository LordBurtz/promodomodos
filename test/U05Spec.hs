module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import qualified U05.Solution as S
import U05.Solution (Player(..), Foot(..), Position(..))

main :: IO ()
main = hspec $ do
  let messi   = Player "Messi"    "Inter Miami" 10 LeftF  Forward
      suarez  = Player "Suarez"   "Inter Miami"  9 RightF Forward
      busq    = Player "Busquets" "Inter Miami"  5 RightF Midfielder
      alba    = Player "Alba"     "Inter Miami"  3 LeftF  Defender
      martinez= Player "Martinez" "Inter Miami"  1 RightF Goalkeeper
      benzema = Player "Benzema"  "Al-Ittihad"   9 RightF Forward

  describe "sameTeam" $ do
    it "empty is trivially True"  $ S.sameTeam [] `shouldBe` True
    it "single is True"           $ S.sameTeam [messi] `shouldBe` True
    it "same team"                $ S.sameTeam [messi, suarez, alba] `shouldBe` True
    it "mixed teams"              $ S.sameTeam [messi, benzema] `shouldBe` False

  describe "uniqueNumbers" $ do
    it "empty"               $ S.uniqueNumbers [] `shouldBe` True
    it "all different"       $ S.uniqueNumbers [messi, suarez, busq] `shouldBe` True
    it "duplicate 9"         $ S.uniqueNumbers [suarez, benzema] `shouldBe` False

  describe "coverPositions" $ do
    it "empty -> False"                 $ S.coverPositions [] `shouldBe` False
    it "all positions present"          $
      S.coverPositions [messi, busq, alba, martinez] `shouldBe` True
    it "missing goalkeeper"             $
      S.coverPositions [messi, busq, alba] `shouldBe` False
