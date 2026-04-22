module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import qualified U10.Student as S

main :: IO ()
main = hspec $ stubCatch $ do
  describe "sing" $ do
    it "laut uppercases"     $ S.sing "laut"  "Hello" `shouldBe` "HELLO"
    it "leise lowercases"    $ S.sing "leise" "Hello" `shouldBe` "hello"
    it "unknown keeps as-is" $ S.sing "mezzo" "Hello" `shouldBe` "Hello"

  describe "change" $ do
    it "replaces Macarena by name" $
      S.change "Haskell" "dale a tu cuerpo alegria Macarena"
        `shouldBe` "dale a tu cuerpo alegria Haskell\n"
    it "leaves other words alone" $
      S.change "X" "foo bar" `shouldBe` "foo bar\n"

  describe "change' / change''" $ do
    it "change' same as change"  $
      S.change' "X" "hola Macarena" `shouldBe` "hola X\n"
    it "change'' is substring"   $
      S.change'' "X" "heyMacarenahey" `shouldBe` "heyXhey"

  describe "dictLookup" $ do
    let d = [("hallo", "servus"), ("gut", "guad"), ("hallo", "grias di")]
    it "multiple translations" $ S.dictLookup d "hallo" `shouldBe` ["servus", "grias di"]
    it "single translation"    $ S.dictLookup d "gut" `shouldBe` ["guad"]
    it "missing"               $ S.dictLookup d "tschuess" `shouldBe` []

  describe "dictLookupFirst" $ do
    let d = [("hallo", "servus"), ("hallo", "grias di")]
    it "picks first match"  $ S.dictLookupFirst d "hallo" `shouldBe` "servus"
    it "falls back to word" $ S.dictLookupFirst d "unknown" `shouldBe` "unknown"
