module U13.Solution where

import Data.List (sort)
import Control.Monad ((<=<))

-- Aufgabe 1: arithmetic without stdlib
succ' :: Integer -> Integer
succ' x = x + 1

pred' :: Integer -> Integer
pred' x = x - 1

opp' :: Integer -> Integer
opp' x = - x

plus :: Integer -> Integer -> Integer
plus 0 y = y
plus x y | x > 0     = plus (pred' x) (succ' y)
         | otherwise = plus (succ' x) (pred' y)

minus :: Integer -> Integer -> Integer
minus x 0 = x
minus x y | y > 0     = minus (pred' x) (pred' y)
          | otherwise = minus (succ' x) (succ' y)

mult :: Integer -> Integer -> Integer
mult 0 _ = 0
mult x y | x > 0     = plus y        (mult (pred' x) y)
         | otherwise = plus (opp' y) (mult (succ' x) y)

fact :: Integer -> Integer
fact 0 = 1
fact x | x > 0     = mult x $ fact (pred' x)
       | otherwise = mult x $ fact (succ' x)

-- Aufgabe 2: Default class
class Default a where
  def :: a

instance Default Integer where def = 0
instance Default Bool    where def = False
instance Default (Maybe a) where def = Nothing
instance Default [a]     where def = []
instance Default a => Default (Either a b) where def = Left def
instance Default ()      where def = ()
instance (Default a, Default b) => Default (a, b) where def = (def, def)
instance Default b => Default (a -> b) where def = \_ -> def

failSafe :: Default a => Maybe a -> a
failSafe Nothing  = def
failSafe (Just x) = x

-- Aufgabe 3: Don't
functorReplace :: Functor f => a -> f b -> f a
functorReplace x = fmap (const x)

don't :: Monad m => m a -> m ()
don't _ = pure ()

-- Aufgabe 4: Team Monoid/Ord
data Team = Team { name :: String
                 , nW   :: Int
                 , nD   :: Int
                 , nL   :: Int
                 , nGF  :: Int
                 , nGA  :: Int
                 } deriving (Eq, Show)

instance Ord Team where
  t1 `compare` t2 = (points t1 `compare` points t2)
         `mappend` (difference t1 `compare` difference t2)
         `mappend` (name t2 `compare` name t1)
    where points team     = 3 * nW team + nD team
          difference team = nGF team - nGA team

sortedBundesliga :: [Team] -> [Team]
sortedBundesliga = reverse . sort

-- Aufgabe 5: knight
type KnightPos = (Int, Int)

moveKnight :: KnightPos -> [KnightPos]
moveKnight (c, r) = filter onBoard
  [ (c+2, r-1), (c+2, r+1), (c-2, r-1), (c-2, r+1)
  , (c+1, r-2), (c+1, r+2), (c-1, r-2), (c-1, r+2)
  ]
  where onBoard (c', r') = c' `elem` [1..8] && r' `elem` [1..8]

in3Moves :: KnightPos -> [KnightPos]
in3Moves start = return start >>= moveKnight >>= moveKnight >>= moveKnight

reachIn3Moves :: KnightPos -> KnightPos -> Bool
reachIn3Moves start end = end `elem` in3Moves start

inXMoves :: Int -> KnightPos -> [KnightPos]
inXMoves x = foldr (<=<) return (replicate x moveKnight)

reachInXMoves :: Int -> KnightPos -> KnightPos -> Bool
reachInXMoves x start end = end `elem` inXMoves x start

-- Aufgabe 6: pokemon parse (IO helpers omitted)
data Pokemon = Pokemon { pID     :: Int
                       , pName   :: String
                       , pHealth :: Integer
                       , pAttack :: Integer
                       , pType   :: String
                       } deriving Eq

instance Show Pokemon where
  show poke = show (pID poke) ++ ": " ++ pName poke
           ++ " / HP " ++ show (pHealth poke)
           ++ " / AP " ++ show (pAttack poke)
           ++ " / TYPE " ++ pType poke

pokeParse :: String -> Pokemon
pokeParse line =
  let fields = words line
  in Pokemon (read (fields !! 0))
             (fields !! 1)
             (read (fields !! 2))
             (read (fields !! 3))
             (fields !! 4)
