module U04.Solution where

isPalindrome :: String -> Bool
isPalindrome []  = True
isPalindrome [_] = True
isPalindrome xs  = head xs == last xs && isPalindrome (init (tail xs))

sieve :: Integer -> [Integer]
sieve n = sieve' [2..n]

sieve' :: [Integer] -> [Integer]
sieve' []     = []
sieve' (x:xs) = x : sieve' [y | y <- xs, y `mod` x /= 0]

quicksort :: [Integer] -> [Integer]
quicksort []     = []
quicksort (x:xs) = smallerSorted ++ [x] ++ biggerSorted
  where smallerSorted = quicksort [a | a <- xs, a <= x]
        biggerSorted  = quicksort [a | a <- xs, a >  x]
