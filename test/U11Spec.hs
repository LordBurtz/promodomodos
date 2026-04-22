module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import U11.Student

takeL :: Int -> Liste a -> [a]
takeL 0 _           = []
takeL _ Nil         = []
takeL n (Cons x xs) = x : takeL (n-1) xs

fromList :: [a] -> Liste a
fromList = foldr Cons Nil

main :: IO ()
main = hspec $ stubCatch $ do
  describe "negateFunctor" $ do
    it "Maybe"  $ negateFunctor (Just (3 :: Int)) `shouldBe` Just (-3)
    it "list"   $ negateFunctor [1,2,3 :: Int] `shouldBe` [-1,-2,-3]
    it "Nothing"$ negateFunctor (Nothing :: Maybe Int) `shouldBe` Nothing

  describe "Liste Functor" $ do
    it "maps over Cons" $
      takeL 3 (fmap (+1) (fromList [1,2,3 :: Int])) `shouldBe` [2,3,4]
    it "Nil"            $ (fmap (+ (1 :: Int)) Nil :: Liste Int) `shouldBe` Nil

  describe "Liste Applicative" $ do
    it "zipWith-like" $
      takeL 3 (fromList [(+1),(*2),negate] <*> fromList [10,10,10 :: Int])
        `shouldBe` [11,20,-10]
    it "pure is infinite" $
      takeL 4 (pure (7 :: Int) :: Liste Int) `shouldBe` [7,7,7,7]

  describe "withdraw" $ do
    it "normal"          $ withdraw 20 (10, 100) `shouldBe` Just (30, 100)
    it "negative fails"  $ withdraw (-1) (0, 100) `shouldBe` Nothing
    it "overdraw fails"  $ withdraw 50 (60, 100) `shouldBe` Nothing

  describe "deposit" $ do
    it "normal"          $ deposit 50 (10, 100) `shouldBe` Just (10, 150)
    it "negative fails"  $ deposit (-5) (0, 0) `shouldBe` Nothing

  describe "accountState" $ do
    it "balance"         $ accountState (30, 100) `shouldBe` Just 70
    it "negative ok"     $ accountState (150, 100) `shouldBe` Just (-50)

  describe "Box Functor" $ do
    it "Full"  $ fmap (+1) (Full (3 :: Int)) `shouldBe` Full 4
    it "Empty" $ fmap (+ (1 :: Int)) (Empty "err" :: Box Int) `shouldBe` Empty "err"

  describe "Box Applicative" $ do
    it "Full <*> Full"   $ (Full (+1) <*> Full (3 :: Int)) `shouldBe` Full 4
    it "Empty f"         $ ((Empty "e" :: Box (Int -> Int)) <*> Full 3) `shouldBe` Empty "e"
    it "Full f <*> Empty" $ (Full (+ (1 :: Int)) <*> (Empty "x" :: Box Int)) `shouldBe` Empty "x"

  describe "Box Monad" $ do
    it "Full bind"    $ (Full (3 :: Int) >>= \x -> Full (x*2)) `shouldBe` Full 6
    it "Empty short-circuits" $
      ((Empty "gone" :: Box Int) >>= \x -> Full (x+1)) `shouldBe` Empty "gone"
