module U10.Solution where

import Data.Char (toUpper, toLower)

sing :: String -> String -> String
sing style lyrics | style == "laut"  = [toUpper c | c <- lyrics]
                  | style == "leise" = [toLower c | c <- lyrics]
                  | otherwise        = lyrics

change :: String -> String -> String
change name song = unlines [ unwords [ if w == "Macarena" then name else w
                                     | w <- words l ]
                           | l <- lines song ]

change' :: String -> String -> String
change' name song = unlines $ map (unwords . map replace . words) $ lines song
  where replace w = if w == "Macarena" then name else w

change'' :: String -> String -> String
change'' name = replace
  where replace ('M':'a':'c':'a':'r':'e':'n':'a':xs) = name ++ replace xs
        replace (x:xs) = x : replace xs
        replace []     = []

dictLookup :: [(String, String)] -> String -> [String]
dictLookup dict word = map snd $ filter ((== word) . fst) dict

dictLookupFirst :: [(String, String)] -> String -> String
dictLookupFirst dict word = case dictLookup dict word of
                              (x:_) -> x
                              _     -> word
