{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
lista :: [Int]
lista = [5,1,10,3,9]

get_menor :: [Int] -> Int
get_menor [x] = x
get_menor (x:xs) | x < get_menor xs = x
                 | otherwise = get_menor xs

remove_menor :: [Int] -> [Int]
remove_menor [] = []
remove_menor (x:xs) | x == get_menor (x:xs) = xs
                    | otherwise = x:remove_menor xs


aux_ordena :: [Int] -> [Int] -> [Int]
aux_ordena lista_ordenada [] = lista_ordenada
aux_ordena lista_ordenada (x:xs) = aux_ordena (lista_ordenada++[get_menor (x:xs)]) (remove_menor (x:xs))

ordenar_cres :: [Int] -> [Int]
ordenar_cres [] = []
ordenar_cres lista = aux_ordena [] lista


