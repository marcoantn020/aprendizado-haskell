import System.Random
import System.IO

list = [x | x <- [1 .. 10]]
binBusca :: [Int] -> Int -> Int -> Int -> Int -> Int
binBusca lista numero limitBaixo limitAlto tentativas
            | lista!!meio > numero = binBusca lista numero limitBaixo meio (tentativas + 1)
            | lista!!meio < numero = binBusca lista numero meio limitAlto (tentativas + 1)
            | otherwise = tentativas
            where
              meio = (limitAlto + limitBaixo) `div` 2


main :: IO ()
main = do
  num <- randomRIO (1, length list)
  putStrLn ("numero sorteado: " ++ show num)
  putStrLn ("numero de tentativas: " ++ show (binBusca list num 0 (length list) 1))