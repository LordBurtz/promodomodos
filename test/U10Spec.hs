module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import U10.Student

main :: IO ()
main = hspec $ stubCatch $ do
  describe "sing" $ do
    it "laut uppercases"     $ sing "laut"  "Hello" `shouldBe` "HELLO"
    it "leise lowercases"    $ sing "leise" "Hello" `shouldBe` "hello"
    it "unknown keeps as-is" $ sing "mezzo" "Hello" `shouldBe` "Hello"

  describe "change" $ do
    it "replaces Macarena by name" $
      change "Haskell" "dale a tu cuerpo alegria Macarena"
        `shouldBe` "dale a tu cuerpo alegria Haskell\n"
    it "leaves other words alone" $
      change "X" "foo bar" `shouldBe` "foo bar\n"

  describe "change' / change''" $ do
    it "change' same as change"  $
      change' "X" "hola Macarena" `shouldBe` "hola X\n"
    it "change'' is substring"   $
      change'' "X" "heyMacarenahey" `shouldBe` "heyXhey"

  describe "dictLookup" $ do
    let d = [("hallo", "servus"), ("gut", "guad"), ("hallo", "grias di")]
    it "multiple translations" $ dictLookup d "hallo" `shouldBe` ["servus", "grias di"]
    it "single translation"    $ dictLookup d "gut" `shouldBe` ["guad"]
    it "missing"               $ dictLookup d "tschuess" `shouldBe` []

  describe "dictLookupFirst" $ do
    let d = [("hallo", "servus"), ("hallo", "grias di")]
    it "picks first match"  $ dictLookupFirst d "hallo" `shouldBe` "servus"
    it "falls back to word" $ dictLookupFirst d "unknown" `shouldBe` "unknown"
