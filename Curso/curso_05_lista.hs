{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
size_list :: [a] -> Int
size_list = foldr (\ x -> (+) 1) 0

size_list' :: [a] -> Int
size_list' [] = 0
size_list' (x:xs) = 1 + size_list xs


isEqual :: [Int] -> [Int] -> Bool
isEqual [] [] = True
isEqual [] _ = False
isEqual _ [] = False
isEqual (a:b) (c:d) | a == c = isEqual b d
                    | otherwise = False

invLista :: [t] -> [t] -> [t]
invLista [] lista = lista
invLista (x:xs) lista = invLista xs lista++[x]

inverteLista :: [a] -> [a]
inverteLista [] = []
inverteLista lista = invLista lista []

inverteLista' :: [a] -> [a]
inverteLista' [] = []
inverteLista' (x:xs) = inverteLista' xs ++ [x]

---- exercicios -----
pertence :: [Int] -> Int -> Bool
pertence [] _ = False
pertence (x:xs) n | x == n = True
                  | otherwise = pertence xs n


maiorLista :: [Int] -> Int
maiorLista [] = 0
maiorLista [a] = a
maiorLista (x:xs) | x > maiorLista xs = x
                  | otherwise = maiorLista xs


saoPares :: [Int] -> Bool
saoPares [] = True
saoPares (x:xs) | mod x 2 == 1 = False
                | otherwise = saoPares xs



