module U06.Solution where

type Benutzer = String
type Aufgabe  = String

data Rolle   = Crewmate | Impostor              deriving (Show, Read, Eq)
data Zustand = Tot | Lebendig                   deriving (Show, Read, Eq)
data Farbe   = Blau | Rot | Lila | Gelb | Rosa  deriving (Show, Read, Eq, Enum)

data Astronaut = Astronaut { benutzername :: Benutzer
                           , rolle        :: Rolle
                           , zustand      :: Zustand
                           , aufgaben     :: [Aufgabe]
                           , farbe        :: Farbe
                           }

instance Eq Astronaut where
  a1 == a2 = benutzername a1 == benutzername a2 && farbe a1 == farbe a2

instance Show Astronaut where
  show a = benutzername a ++ ":" ++ show (farbe a)

istCrewmate :: Astronaut -> Bool
istCrewmate = (Crewmate ==) . rolle

istImpostor :: Astronaut -> Bool
istImpostor = not . istCrewmate

istLebendig :: Astronaut -> Bool
istLebendig = (Lebendig ==) . zustand

istTot :: Astronaut -> Bool
istTot = not . istLebendig

-- Aufgabe 2: eigener Listentyp
data ML a = E | L a (ML a) deriving Show

myList :: ML Integer
myList = L 1 (L 2 (L 3 (L 4 E)))

myHead :: ML a -> a
myHead E       = error "empty list"
myHead (L x _) = x

myAppend :: ML a -> ML a -> ML a
myAppend E ys        = ys
myAppend (L x xs) ys = L x (myAppend xs ys)

myAdd :: Num a => ML a -> ML a -> ML a
myAdd E _ = E
myAdd _ E = E
myAdd (L x xs) (L y ys) = L (x + y) (myAdd xs ys)

myString :: Show a => ML a -> String
myString E        = ""
myString (L x E)  = show x
myString (L x xs) = show x ++ ", " ++ myString xs

myLess :: Ord a => ML a -> ML a -> Bool
myLess _ E = False
myLess E _ = True
myLess (L x xs) (L y ys) | x < y     = True
                         | x > y     = False
                         | otherwise = myLess xs ys

-- Aufgabe 3: Funktionen höherer Ordnung
length' :: [a] -> Int
length' = foldl (\x _ -> x + 1) 0

length'' :: [a] -> Int
length'' = foldr (\_ x -> x + 1) 0

any' :: (a -> Bool) -> [a] -> Bool
any' f = foldl (\acc x -> acc || f x) False

any'' :: (a -> Bool) -> [a] -> Bool
any'' f = foldr ((||) . f) False

maximum' :: Ord a => [a] -> a
maximum' (x:xs) = foldl (\acc y -> if y > acc then y else acc) x xs
maximum' []     = error "maximum' of empty list"

maximum'' :: Ord a => [a] -> a
maximum'' (x:xs) = foldr (\y acc -> if y > acc then y else acc) x xs
maximum'' []     = error "maximum'' of empty list"

unzip' :: [(a, b)] -> ([a], [b])
unzip' = foldl (\(xs, ys) (x, y) -> (xs ++ [x], ys ++ [y])) ([], [])

unzip'' :: [(a, b)] -> ([a], [b])
unzip'' = foldr (\(x, y) (xs, ys) -> (x:xs, y:ys)) ([], [])
