{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use newtype instead of data" #-}
module Conjunto (Conjunto, adicionar, novo, existe, vazio, remover) where

data Conjunto t = C [t]
                    deriving (Show, Ord, Eq)

novo :: Conjunto t
novo = C []

existe :: Eq t => Conjunto t -> t -> Bool
existe (C []) _ = False
existe (C (x:xs)) e
                    | e == x = True
                    | otherwise = existe (C xs) e

adicionar :: Eq t => Conjunto t -> t -> Conjunto t
adicionar (C lista) e
                        | not (existe (C lista) e) = C (e:lista)
                        | otherwise = C lista

vazio :: Eq t => Conjunto t -> Bool
vazio (C []) = True
vazio _ = False

remover :: Eq t => Conjunto t -> t -> Conjunto t
remover (C []) _ = C []
remover (C (x:xs)) e
                    | not (existe (C (x:xs)) e) = C (x:xs)
                    | x == e = C xs
                    | otherwise = remover (C (xs ++ [x])) e

conjunto = C [1,2,3,4]




