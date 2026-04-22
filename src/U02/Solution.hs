module U02.Solution where

alleGleich :: Integer -> Integer -> Integer -> Bool
alleGleich a b c = (a == b) && (b == c)

ungerade :: Integer -> Bool
ungerade a = a `mod` 2 == 1

ende :: String -> Char
ende xs = xs !! (length xs - 1)

rest :: String -> String
rest xs = drop 1 xs

laenge :: String -> Integer
laenge xs = sum [ 1 | _ <- xs ]

vokale :: String -> String
vokale xs = [ x | x <- xs, x `elem` "AEIOUaeiou" ]

faktoren :: Integer -> [Integer]
faktoren n = [ x | x <- [1..n], n `mod` x == 0 ]

div8Rest4 :: Integer -> Integer -> [Integer]
div8Rest4 n m = [ x | x <- [n..m], x `mod` 8 == 4 ]

geradeZahlen2 :: [Integer] -> [Integer]
geradeZahlen2 xs = [ if x `mod` 2 == 0 then x else 2 * x | x <- xs ]

pytri :: Integer -> [(Integer, Integer, Integer)]
pytri n = [ (a, b, c) | a <- [1..n], b <- [1..n], c <- [1..n], a^2 == b^2 + c^2 ]
