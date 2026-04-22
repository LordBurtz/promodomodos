module Main where

import Test.Hspec ( hspec, describe, it, shouldBe )
import SpecHelpers (stubCatch)
import U09.Student 

main :: IO ()
main = hspec $ stubCatch $ do
  let tree        = Node 6 (Node 1 Empty (Node 3 Empty (leaf 5)))
                           (Node 8 Empty (Node 12 (leaf 9) Empty))
      balanced    = Node 6 (Node 3 (leaf 1) (leaf 5)) (Node 9 (leaf 8) (leaf 12))
      badBst      = Node 10 (Node 3 (leaf 1) (leaf 9)) (Node 9 (leaf 6) (leaf 11)) :: BinTree Int

  describe "leaves" $ do
    it "empty"        $ (leaves Empty :: Int) `shouldBe` 0
    it "single leaf"  $ (leaves (leaf 'a') :: Int) `shouldBe` 1
    it "tree"         $ (leaves tree :: Int) `shouldBe` 2
    it "balanced"     $ (leaves balanced :: Int) `shouldBe` 4

  describe "search" $ do
    it "finds root"      $ search 6 tree `shouldBe` True
    it "finds leaf"      $ search 5 tree `shouldBe` True
    it "absent"          $ search 7 tree `shouldBe` False
    it "empty"           $ search (0 :: Int) Empty `shouldBe` False

  describe "expand" $ do
    it "insert into empty"   $ expand (4 :: Int) Empty `shouldBe` leaf 4
    it "search after insert" $ search 7 (expand 7 tree) `shouldBe` True
    it "duplicate keeps tree" $ expand 6 tree `shouldBe` tree

  describe "findMin / findMax" $ do
    it "findMin empty"   $ findMin (Empty :: BinTree Int) `shouldBe` Nothing
    it "findMin tree"    $ findMin tree `shouldBe` Just 1
    it "findMax tree"    $ findMax tree `shouldBe` Just 12

  describe "isBST" $ do
    it "empty is BST"         $ isBST (Empty :: BinTree Int) `shouldBe` True
    it "valid tree is BST"    $ isBST tree `shouldBe` True
    it "balanced is BST"      $ isBST balanced `shouldBe` True
    it "bad tree is not BST"  $ isBST badBst `shouldBe` False

  describe "Term eval" $ do
    let t1 = BinTerm Times (BinTerm Plus (C 5) (C 4)) (BinTerm Minus (C 3) (C 2))
        t2 = BinTerm Times (BinTerm Plus (C 5) (UnTerm Negate (C 4)))
                           (BinTerm Minus (C 3) (C 2))
    it "(5+4)*(3-2) = 9"          $ (eval t1 :: Integer) `shouldBe` 9
    it "(5+(-4))*(3-2) = 1"       $ (eval t2 :: Integer) `shouldBe` 1
    it "division integer"         $ (eval (BinTerm Division (C 10) (C 3)) :: Integer) `shouldBe` 3

  describe "Term simplify" $ do
    it "-(-5) = 5"           $ simplify (UnTerm Negate (UnTerm Negate (C 5))) `shouldBe` (C 5 :: Term Integer)
    it "x + (-y) = x - y"    $ simplify (BinTerm Plus (C 3) (UnTerm Negate (C 2))) `shouldBe` BinTerm Minus (C 3) (C 2)
    it "x - (-y) = x + y"    $ simplify (BinTerm Minus (C 3) (UnTerm Negate (C 2))) `shouldBe` BinTerm Plus (C 3) (C 2)
