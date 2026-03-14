{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use newtype instead of data" #-}
module Fila where

data Fila t = F [t]
                deriving (Show)

novaFila :: Fila t
novaFila = F []

inserirFila :: Fila t -> t -> Fila t
inserirFila (F lista) n = F (lista ++ [n])

removerFila :: Fila t -> Fila t
removerFila (F []) = error "Fila vazia"
removerFila (F (x:xs)) = F xs

topoFila :: Fila t -> t
topoFila (F []) = error "Fila vazia"
topoFila (F (x:xs)) = x

filaVazia :: Fila t -> Bool
filaVazia (F []) = True
filaVazia _ = False

getFila = F [1..4]
