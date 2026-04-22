module U07.Solution where

elem' :: Eq a => a -> [a] -> Bool
elem' x = foldl (\acc y -> x == y || acc) False

elem'' :: Eq a => a -> [a] -> Bool
elem'' x = foldr (\y acc -> x == y || acc) False

all' :: (a -> Bool) -> [a] -> Bool
all' f = foldl (\acc x -> f x && acc) True

all'' :: (a -> Bool) -> [a] -> Bool
all'' f = foldr ((&&) . f) True

reverse' :: [a] -> [a]
reverse' = foldl (\acc x -> x : acc) []

reverse'' :: [a] -> [a]
reverse'' = foldl (flip (:)) []

takeWhile' :: (a -> Bool) -> [a] -> [a]
takeWhile' f = foldr (\x acc -> if f x then x:acc else []) []

chain :: Integral a => a -> [a]
chain 1 = [1]
chain n | even n = n : chain (n `div` 2)
        | odd n  = n : chain (n * 3 + 1)
