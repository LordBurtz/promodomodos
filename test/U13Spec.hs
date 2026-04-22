module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import Data.List (sort)
import qualified U13.Solution as S
import U13.Solution (Team(..), Pokemon(..))

main :: IO ()
main = hspec $ do
  describe "arithmetic" $ do
    it "plus positive"    $ S.plus 3 4 `shouldBe` 7
    it "plus neg left"    $ S.plus (-3) 4 `shouldBe` 1
    it "plus neg right"   $ S.plus 3 (-4) `shouldBe` (-1)
    it "minus positive"   $ S.minus 10 3 `shouldBe` 7
    it "minus negative"   $ S.minus 3 (-4) `shouldBe` 7
    it "mult positive"    $ S.mult 3 4 `shouldBe` 12
    it "mult by zero"     $ S.mult 0 10 `shouldBe` 0
    it "mult negative"    $ S.mult (-3) 4 `shouldBe` (-12)
    it "fact 0"           $ S.fact 0 `shouldBe` 1
    it "fact 5"           $ S.fact 5 `shouldBe` 120

  describe "Default / failSafe" $ do
    it "Integer def"        $ (S.def :: Integer) `shouldBe` 0
    it "Bool def"           $ (S.def :: Bool) `shouldBe` False
    it "Maybe def"          $ (S.def :: Maybe Int) `shouldBe` Nothing
    it "list def"           $ (S.def :: [Int]) `shouldBe` []
    it "unit def"           $ (S.def :: ()) `shouldBe` ()
    it "tuple def"          $ (S.def :: (Integer, Bool)) `shouldBe` (0, False)
    it "failSafe Nothing"   $ (S.failSafe Nothing :: Integer) `shouldBe` 0
    it "failSafe Just"      $ S.failSafe (Just (5 :: Integer)) `shouldBe` 5

  describe "functorReplace / don't" $ do
    it "replace in Just"    $ S.functorReplace (5 :: Int) (Just (0 :: Int)) `shouldBe` Just 5
    it "replace in list"    $ S.functorReplace (5 :: Int) [1, 2, 3 :: Int] `shouldBe` [5, 5, 5]
    it "don't Maybe"        $ S.don't (Just (3 :: Int)) `shouldBe` Just ()

  describe "Team Ord" $ do
    let leverkusen = Team "Bayer 04 Leverkusen" 28 6 0 90 20
        stuttgart  = Team "VfB Stuttgart"       24 4 6 80 40
        bayern     = Team "Bayern Muenchen"     24 4 6 45 45
        dortmund   = Team "Borussia Dortmund"   20 5 9 60 25
        leipzig    = Team "Corporation Leipzig" 20 5 9 60 25
        teams      = [bayern, dortmund, leipzig, leverkusen, stuttgart]
    it "leverkusen on top" $
      head (S.sortedBundesliga teams) `shouldBe` leverkusen
    it "same points: higher diff wins" $
      compare stuttgart bayern `shouldBe` GT
    it "alphabetical reverse tiebreak" $
      compare leipzig dortmund `shouldBe` LT
    it "sortedBundesliga is reverse sort" $
      S.sortedBundesliga teams `shouldBe` reverse (sort teams)

  describe "knight" $ do
    it "moveKnight from corner"  $
      sort (S.moveKnight (1, 1)) `shouldBe` sort [(3, 2), (2, 3)]
    it "moveKnight from center" $
      length (S.moveKnight (4, 4)) `shouldBe` 8
    it "reachIn3Moves yes"  $ S.reachIn3Moves (6, 2) (6, 1) `shouldBe` True
    it "reachIn3Moves no"   $ S.reachIn3Moves (6, 2) (7, 3) `shouldBe` False
    it "inXMoves 0 is self" $ S.inXMoves 0 (4, 4) `shouldBe` [(4, 4)]
    it "inXMoves 1 == moveKnight" $
      sort (S.inXMoves 1 (4, 4)) `shouldBe` sort (S.moveKnight (4, 4))
    it "reachInXMoves 2"    $ S.reachInXMoves 2 (1, 1) (1, 1) `shouldBe` True

  describe "pokeParse" $ do
    it "parses a line" $ do
      let p = S.pokeParse "25 Pikachu 35 55 Electric"
      pID p `shouldBe` 25
      pName p `shouldBe` "Pikachu"
      pHealth p `shouldBe` 35
      pAttack p `shouldBe` 55
      pType p `shouldBe` "Electric"
