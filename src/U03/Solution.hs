module U03.Solution where

note :: Double -> (Integer, String)
note score | score >= limit1 = (1, "sehr gut")
           | score >= limit2 = (2, "gut")
           | score >= limit3 = (3, "befriedigend")
           | score >= limit4 = (4, "ausreichend")
           | otherwise       = (5, "nicht ausreichend")
  where equalArea = 50 / 4
        limit4 = 50
        limit3 = limit4 + equalArea
        limit2 = limit3 + equalArea
        limit1 = limit2 + equalArea

tax :: Double -> Double
tax income | income <= limitLow  = 0
           | income <= limitMid  = rateLow  * (income - limitLow)  + tax limitLow
           | income <= limitHigh = rateMid  * (income - limitMid)  + tax limitMid
           | otherwise           = rateHigh * (income - limitHigh) + tax limitHigh
  where (rateLow,  rateMid,  rateHigh)  = (0.1, 0.2, 0.3)
        (limitLow, limitMid, limitHigh) = (10000, 30000, 70000)

length' :: [a] -> Integer
length' []     = 0
length' (_:xs) = 1 + length' xs

length'' :: [a] -> Integer
length'' xs = len xs 0
  where len []     acc = acc
        len (_:ys) acc = len ys (1 + acc)

reverse' :: [a] -> [a]
reverse' []     = []
reverse' (x:xs) = reverse' xs ++ [x]

reverse'' :: [a] -> [a]
reverse'' xs = rev xs []
  where rev []     acc = acc
        rev (y:ys) acc = rev ys (y:acc)

append' :: [a] -> [a] -> [a]
append' []     ys = ys
append' (x:xs) ys = x : append' xs ys

append'' :: [a] -> [a] -> [a]
append'' xs []     = xs
append'' xs (y:ys) = append'' (xs ++ [y]) ys

take' :: Integer -> [a] -> [a]
take' _ []     = []
take' z (x:xs) | z <= 0    = []
               | otherwise = x : take' (z - 1) xs

take'' :: Integer -> [a] -> [a]
take'' z xs = tk z xs []
  where tk _ []     acc = acc
        tk k (y:ys) acc | k <= 0    = acc
                        | otherwise = tk (k - 1) ys (acc ++ [y])
