module Main where

import Test.Hspec ( hspec, describe, it, shouldBe, shouldReturn )
import Data.IORef ( IORef, modifyIORef, newIORef, readIORef )
import qualified U12.Solution as S
import U12.Solution (Logger(..), Match(..))

-- helper: run a chain in IO that records each step into an IORef
step :: IORef [Int] -> Int -> Int -> IO Int
step ref next x = do
  modifyIORef ref (++ [x])
  return next

main :: IO ()
main = hspec $ do
  describe "chainAction1" $ do
    it "empty returns start" $ do
      r <- S.chainAction1 (5 :: Int) []
      r `shouldBe` 5
    it "threads through actions" $ do
      ref <- newIORef []
      r <- S.chainAction1 (1 :: Int) [step ref 3, step ref 4, step ref 9]
      r `shouldBe` 9
      readIORef ref `shouldReturn` [1, 3, 4]

  describe "chainAction2" $ do
    it "same as chainAction1" $ do
      ref <- newIORef []
      r <- S.chainAction2 (1 :: Int) [step ref 3, step ref 4, step ref 9]
      r `shouldBe` 9
      readIORef ref `shouldReturn` [1, 3, 4]

  describe "chainAction3" $ do
    it "same as chainAction1" $ do
      ref <- newIORef []
      r <- S.chainAction3 (1 :: Int) [step ref 3, step ref 4, step ref 9]
      r `shouldBe` 9
      readIORef ref `shouldReturn` [1, 3, 4]

  describe "Logger Functor/Applicative/Monad" $ do
    it "fmap preserves logs" $
      fmap (+1) (Logger (3 :: Int) ["a"]) `shouldBe` Logger 4 ["a"]
    it "pure has empty log" $
      (pure (5 :: Int) :: Logger Int) `shouldBe` Logger 5 []
    it "<*> concatenates logs" $
      (Logger (+1) ["f"] <*> Logger (3 :: Int) ["x"]) `shouldBe` Logger 4 ["f","x"]
    it ">>= concatenates logs" $
      (Logger (3 :: Int) ["a"] >>= \x -> Logger (x+1) ["b"]) `shouldBe` Logger 4 ["a","b"]

  describe "startMatch / score / endMatch" $ do
    it "startMatch logs the start" $ do
      let Logger m logs = S.startMatch "ARG" "FRA"
      homeTeam m `shouldBe` "ARG"
      awayTeam m `shouldBe` "FRA"
      homeScore m `shouldBe` 0
      awayScore m `shouldBe` 0
      logs `shouldBe` ["Match starts between ARG and FRA"]
    it "scoreHome increments home score" $ do
      let Logger m _ = S.scoreHome "Messi" 23 (Match "ARG" "FRA" 0 0)
      homeScore m `shouldBe` 1
      awayScore m `shouldBe` 0
    it "scoreAway increments away score" $ do
      let Logger m _ = S.scoreAway "Mbappe" 80 (Match "ARG" "FRA" 0 0)
      awayScore m `shouldBe` 1
    it "endMatch home wins" $ do
      let Logger _ logs = S.endMatch (Match "ARG" "FRA" 3 2)
      logs `shouldBe` ["ARG wins!"]
    it "endMatch away wins" $ do
      let Logger _ logs = S.endMatch (Match "ARG" "FRA" 1 2)
      logs `shouldBe` ["FRA wins!"]
    it "endMatch tie" $ do
      let Logger _ logs = S.endMatch (Match "ARG" "FRA" 2 2)
      logs `shouldBe` ["It is a tie... How boring!"]

  describe "worldcup" $ do
    it "final score 3-3 tie" $ do
      let Logger m _ = S.worldcup
      homeScore m `shouldBe` 3
      awayScore m `shouldBe` 3
    it "accumulates log entries in order" $ do
      let Logger _ logs = S.worldcup
      length logs `shouldBe` 8
      head logs `shouldBe` "Match starts between Argentina and France"
      last logs `shouldBe` "It is a tie... How boring!"
