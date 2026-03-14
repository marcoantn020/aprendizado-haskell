import Data.List
import System.IO

questao1 :: Int -> [Int] -> [Int]
questao1 _ [] = []
questao1 n (x:xs)
                | x > n && mod x 3 == 0 = x:questao1 n xs
                | otherwise = questao1 n xs

questao2 :: Int -> [a] -> [a]
questao2 _ [] = []
questao2 n lista = take n lista

questao3 :: Eq t => [t] -> [t] -> [t]
questao3 = intersect

isPrime :: Int -> Bool
isPrime n = (length [x | x <- [1..n], mod n x == 0]) <= 2

fat :: Int -> Int
fat 0 = 1
fat 1 = 1
fat n = n * fat (n -1)

fib :: Int -> Int
fib 1 = 0
fib 2 = 1
fib 3 = 1
fib n = fib (n - 1) + fib (n - 2)

getFibNumber :: Int -> [Int]
getFibNumber n = [fib x | x <- [1..n]]

questao4 :: IO ()
questao4 = do
              putStr "Digite um numero:: "
              num <- getLine
              if isPrime (read num)
                then do
                        putStrLn ("Eh Primo! " ++ "Fatorial: " ++ show (fat (read num)) ++ "; Fibonacci: " ++ show (getFibNumber (fat (read num))))
                else do
                    putStrLn "Nao eh primo!"
                    questao4




