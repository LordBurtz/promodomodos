module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import U08.Student

main :: IO ()
main = hspec $ stubCatch $ do
  describe "ComplexNumber Monoid" $ do
    let z1 = C (2, 3)
        z2 = C (1, -1)
    it "multiplication"     $ (z1 <> z2) `shouldBe` C (2*1 - 3*(-1), 2*(-1) + 3*1)
    it "mempty left id"     $ (mempty <> z1) `shouldBe` z1
    it "mempty right id"    $ (z1 <> mempty) `shouldBe` z1
    it "show positive"      $ show (C (1, 4)) `shouldBe` "1.0 + 4.0i"
    it "show negative imag" $ show (C (2, -3)) `shouldBe` "2.0 - 3.0i"

  describe "op" $ do
    it "0 0 = 1" $ op 0 0 `shouldBe` 1
    it "0 1 = 0" $ op 0 1 `shouldBe` 0
    it "1 0 = 0" $ op 1 0 `shouldBe` 0
    it "1 1 = 1" $ op 1 1 `shouldBe` 1

  describe "Triple" $ do
    let t = Triple 1 2 3 :: Triple Int
    it "tfst"       $ tfst t `shouldBe` 1
    it "tsnd"       $ tsnd t `shouldBe` 2
    it "ttrd"       $ ttrd t `shouldBe` 3
    it "show"       $ show t   `shouldBe` "<1, 2, 3>"
    it "fmap (+1)"  $ fmap (+1) t `shouldBe` Triple 2 3 4
    it "cross i x j = k" $
      x (Triple 1 0 0 :: Triple Int) (Triple 0 1 0) `shouldBe` Triple 0 0 1
    it "cross from PDF: a=(1,2,3) d=(4,5,6)" $
      x (Triple 1 2 3 :: Triple Int) (Triple 4 5 6)
        `shouldBe` Triple (2*6 - 3*5) (3*4 - 1*6) (1*5 - 2*4)
    it "scalarMult 2 (1,2,3)" $
      scalarMult 2 (Triple 1 2 3 :: Triple Int) `shouldBe` Triple 2 4 6
