{-# OPTIONS_GHC -Wno-overlapping-patterns #-}
soma :: Int -> Int
soma 1 = 1
soma n = soma(n-1) + n

fatorial :: Int -> Int
fatorial 0 = 1
fatorial n = fatorial(n-1) * n

fibonacci :: Int -> Int
fibonacci 0 = 0
fibonacci 1 = 1
fibonacci n = fibonacci(n-1) + fibonacci(n-2)