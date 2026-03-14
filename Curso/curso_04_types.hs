{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
type Nome = String
type Idade = Int
type Linguagem = String
type Pessoa = (Nome,Idade,Linguagem)

pessoa :: Pessoa
pessoa = ("Marco", 33, "Haskell")

my_fst :: Pessoa -> Nome
my_fst (nome, idade, linguagem) = nome