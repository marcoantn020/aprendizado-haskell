diff :: String -> String -> String
diff s1 s2 = [if x `elem` s1 then x else '_' | x <- s2]

diff' :: String -> String -> String
diff' [] _ = ""
diff' _ [] = ""
diff' (x:xs) (y:ys)
            | x == y = x:diff' xs ys
            | otherwise = '_':diff' xs ys