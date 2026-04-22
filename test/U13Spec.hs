module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import Data.List (sort)
import U13.Student

main :: IO ()
main = hspec $ stubCatch $ do
  describe "arithmetic" $ do
    it "plus positive"    $ plus 3 4 `shouldBe` 7
    it "plus neg left"    $ plus (-3) 4 `shouldBe` 1
    it "plus neg right"   $ plus 3 (-4) `shouldBe` (-1)
    it "minus positive"   $ minus 10 3 `shouldBe` 7
    it "minus negative"   $ minus 3 (-4) `shouldBe` 7
    it "mult positive"    $ mult 3 4 `shouldBe` 12
    it "mult by zero"     $ mult 0 10 `shouldBe` 0
    it "mult negative"    $ mult (-3) 4 `shouldBe` (-12)
    it "fact 0"           $ fact 0 `shouldBe` 1
    it "fact 5"           $ fact 5 `shouldBe` 120

  describe "Default / failSafe" $ do
    it "Integer def"        $ (def :: Integer) `shouldBe` 0
    it "Bool def"           $ (def :: Bool) `shouldBe` False
    it "Maybe def"          $ (def :: Maybe Int) `shouldBe` Nothing
    it "list def"           $ (def :: [Int]) `shouldBe` []
    it "unit def"           $ (def :: ()) `shouldBe` ()
    it "tuple def"          $ (def :: (Integer, Bool)) `shouldBe` (0, False)
    it "failSafe Nothing"   $ (failSafe Nothing :: Integer) `shouldBe` 0
    it "failSafe Just"      $ failSafe (Just (5 :: Integer)) `shouldBe` 5

  describe "functorReplace / don't" $ do
    it "replace in Just"    $ functorReplace (5 :: Int) (Just (0 :: Int)) `shouldBe` Just 5
    it "replace in list"    $ functorReplace (5 :: Int) [1, 2, 3 :: Int] `shouldBe` [5, 5, 5]
    it "don't Maybe"        $ don't (Just (3 :: Int)) `shouldBe` Just ()

  describe "Team Ord" $ do
    let leverkusen = Team "Bayer 04 Leverkusen" 28 6 0 90 20
        stuttgart  = Team "VfB Stuttgart"       24 4 6 80 40
        bayern     = Team "Bayern Muenchen"     24 4 6 45 45
        dortmund   = Team "Borussia Dortmund"   20 5 9 60 25
        leipzig    = Team "Corporation Leipzig" 20 5 9 60 25
        teams      = [bayern, dortmund, leipzig, leverkusen, stuttgart]
    it "leverkusen on top" $
      head (sortedBundesliga teams) `shouldBe` leverkusen
    it "same points: higher diff wins" $
      compare stuttgart bayern `shouldBe` GT
    it "alphabetical reverse tiebreak" $
      compare leipzig dortmund `shouldBe` LT
    it "sortedBundesliga is reverse sort" $
      sortedBundesliga teams `shouldBe` reverse (sort teams)

  describe "knight" $ do
    it "moveKnight from corner"  $
      sort (moveKnight (1, 1)) `shouldBe` sort [(3, 2), (2, 3)]
    it "moveKnight from center" $
      length (moveKnight (4, 4)) `shouldBe` 8
    it "reachIn3Moves yes"  $ reachIn3Moves (6, 2) (6, 1) `shouldBe` True
    it "reachIn3Moves no"   $ reachIn3Moves (6, 2) (7, 3) `shouldBe` False
    it "inXMoves 0 is self" $ inXMoves 0 (4, 4) `shouldBe` [(4, 4)]
    it "inXMoves 1 == moveKnight" $
      sort (inXMoves 1 (4, 4)) `shouldBe` sort (moveKnight (4, 4))
    it "reachInXMoves 2"    $ reachInXMoves 2 (1, 1) (1, 1) `shouldBe` True

  describe "pokeParse" $ do
    it "parses a line" $ do
      let p = pokeParse "25 Pikachu 35 55 Electric"
      pID p `shouldBe` 25
      pName p `shouldBe` "Pikachu"
      pHealth p `shouldBe` 35
      pAttack p `shouldBe` 55
      pType p `shouldBe` "Electric"
