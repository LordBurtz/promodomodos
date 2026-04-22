module U13.Student where

succ' :: Integer -> Integer
succ' x = x + 1

pred' :: Integer -> Integer
pred' x = x - 1

opp' :: Integer -> Integer
opp' x = - x

plus :: Integer -> Integer -> Integer
plus x y = undefined

minus :: Integer -> Integer -> Integer
minus x y = undefined

mult :: Integer -> Integer -> Integer
mult x y = undefined

fact :: Integer -> Integer
fact x = undefined

class Default a where
  def :: a

instance Default Integer where def = undefined
instance Default Bool    where def = undefined
instance Default (Maybe a) where def = undefined
instance Default [a]     where def = undefined
instance Default a => Default (Either a b) where def = undefined
instance Default ()      where def = undefined
instance (Default a, Default b) => Default (a, b) where def = undefined
instance Default b => Default (a -> b) where def = undefined

failSafe :: Default a => Maybe a -> a
failSafe m = undefined

functorReplace :: Functor f => a -> f b -> f a
functorReplace = undefined

don't :: Monad m => m a -> m ()
don't = undefined

data Team = Team { name :: String
                 , nW   :: Int
                 , nD   :: Int
                 , nL   :: Int
                 , nGF  :: Int
                 , nGA  :: Int
                 } deriving (Eq, Show)

instance Ord Team where
  compare _ _ = undefined

sortedBundesliga :: [Team] -> [Team]
sortedBundesliga = undefined

type KnightPos = (Int, Int)

moveKnight :: KnightPos -> [KnightPos]
moveKnight p = undefined

in3Moves :: KnightPos -> [KnightPos]
in3Moves start = undefined

reachIn3Moves :: KnightPos -> KnightPos -> Bool
reachIn3Moves start end = undefined

inXMoves :: Int -> KnightPos -> [KnightPos]
inXMoves x = undefined

reachInXMoves :: Int -> KnightPos -> KnightPos -> Bool
reachInXMoves x start end = undefined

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
pokeParse line = undefined
