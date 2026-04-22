module U06.Student where

-- Übungsblatt 6: Datentypen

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
  a1 == a2 = undefined

instance Show Astronaut where
  show a = undefined

istCrewmate :: Astronaut -> Bool
istCrewmate a = undefined

istImpostor :: Astronaut -> Bool
istImpostor a = undefined

istLebendig :: Astronaut -> Bool
istLebendig a = undefined

istTot :: Astronaut -> Bool
istTot a = undefined

-- Aufgabe 2: eigener Listentyp
data ML a = E | L a (ML a) deriving Show

myList :: ML Integer
myList = undefined

myHead :: ML a -> a
myHead xs = undefined

myAppend :: ML a -> ML a -> ML a
myAppend xs ys = undefined

myAdd :: Num a => ML a -> ML a -> ML a
myAdd xs ys = undefined

myString :: Show a => ML a -> String
myString xs = undefined

myLess :: Ord a => ML a -> ML a -> Bool
myLess xs ys = undefined

-- Aufgabe 3: Funktionen höherer Ordnung (ohne Rekursion / List-Comprehensions)
length' :: [a] -> Int
length' xs = undefined

length'' :: [a] -> Int
length'' xs = undefined

any' :: (a -> Bool) -> [a] -> Bool
any' f xs = undefined

any'' :: (a -> Bool) -> [a] -> Bool
any'' f xs = undefined

maximum' :: Ord a => [a] -> a
maximum' xs = undefined

maximum'' :: Ord a => [a] -> a
maximum'' xs = undefined

unzip' :: [(a, b)] -> ([a], [b])
unzip' xs = undefined

unzip'' :: [(a, b)] -> ([a], [b])
unzip'' xs = undefined
