module U12.Solution where

import Control.Monad (foldM)

chainAction1 :: Monad m => a -> [a -> m a] -> m a
chainAction1 a1 []     = return a1
chainAction1 a1 (h:t)  = do a2 <- h a1
                            chainAction1 a2 t

chainAction2 :: Monad m => a -> [a -> m a] -> m a
chainAction2 a1 []     = return a1
chainAction2 a1 (h:t)  = h a1 >>= \a2 -> chainAction2 a2 t

chainAction3 :: Monad m => a -> [a -> m a] -> m a
chainAction3 = foldM (\acc f -> f acc)

-- Aufgabe 4: Logger monad
data Logger a = Logger a [String] deriving Eq

instance Show a => Show (Logger a) where
  show (Logger v logs) = show v ++ "\n" ++ unlines (reverse logs)

instance Functor Logger where
  fmap f (Logger x logs) = Logger (f x) logs

instance Applicative Logger where
  pure x = Logger x []
  (Logger f log1) <*> (Logger x log2) = Logger (f x) (log1 ++ log2)

instance Monad Logger where
  return = pure
  (Logger x log1) >>= f = let Logger y log2 = f x in Logger y (log1 ++ log2)

data Match = Match { homeTeam  :: String
                   , awayTeam  :: String
                   , homeScore :: Int
                   , awayScore :: Int
                   } deriving Eq

instance Show Match where
  show m = homeTeam m ++ " " ++ show (homeScore m)
         ++ " - " ++ show (awayScore m) ++ " " ++ awayTeam m

startMatch :: String -> String -> Logger Match
startMatch h a = Logger (Match { homeTeam = h, awayTeam = a
                               , homeScore = 0, awayScore = 0 })
                        ["Match starts between " ++ h ++ " and " ++ a]

endMatch :: Match -> Logger Match
endMatch m | homeScore m > awayScore m = Logger m [homeTeam m ++ " wins!"]
           | homeScore m < awayScore m = Logger m [awayTeam m ++ " wins!"]
           | otherwise                 = Logger m ["It is a tie... How boring!"]

scoreHome :: String -> Int -> Match -> Logger Match
scoreHome p t (Match hT aT hS aS) =
  Logger (Match hT aT (hS + 1) aS) [p ++ " scores at " ++ show t ++ " for " ++ hT]

scoreAway :: String -> Int -> Match -> Logger Match
scoreAway p t (Match hT aT hS aS) =
  Logger (Match hT aT hS (aS + 1)) [p ++ " scores at " ++ show t ++ " for " ++ aT]

worldcup :: Logger Match
worldcup = startMatch "Argentina" "France"
       >>= scoreHome "Messi" 23
       >>= scoreHome "Di Maria" 36
       >>= scoreAway "Mbappe" 80
       >>= scoreAway "Mbappe" 81
       >>= scoreHome "Messi" 108
       >>= scoreAway "Mbappe" 118
       >>= endMatch
