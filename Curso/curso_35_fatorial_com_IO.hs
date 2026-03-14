import System.IO

main :: IO ()
main = do
            putStr "Informe um numero para saber seu fatorial:: "
            n <- getLine
            putStr "O resultado é igual a "
            print (myfatorial (read n))


myfatorial :: Int -> Int
myfatorial 0 = 1
myfatorial n = n * myfatorial (n-1)

