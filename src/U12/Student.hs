module U12.Student where

chainAction1 :: Monad m => a -> [a -> m a] -> m a
chainAction1 = undefined

chainAction2 :: Monad m => a -> [a -> m a] -> m a
chainAction2 = undefined

chainAction3 :: Monad m => a -> [a -> m a] -> m a
chainAction3 = undefined

data Logger a = Logger a [String] deriving Eq

instance Show a => Show (Logger a) where
  show (Logger v logs) = show v ++ "\n" ++ unlines (reverse logs)

instance Functor Logger where
  fmap _ _ = undefined

instance Applicative Logger where
  pure _ = undefined
  _ <*> _ = undefined

instance Monad Logger where
  return = pure
  _ >>= _ = undefined

data Match = Match { homeTeam  :: String
                   , awayTeam  :: String
                   , homeScore :: Int
                   , awayScore :: Int
                   } deriving Eq

instance Show Match where
  show m = homeTeam m ++ " " ++ show (homeScore m)
         ++ " - " ++ show (awayScore m) ++ " " ++ awayTeam m

startMatch :: String -> String -> Logger Match
startMatch h a = undefined

endMatch :: Match -> Logger Match
endMatch m = undefined

scoreHome :: String -> Int -> Match -> Logger Match
scoreHome p t m = undefined

scoreAway :: String -> Int -> Match -> Logger Match
scoreAway p t m = undefined

worldcup :: Logger Match
worldcup = undefined
