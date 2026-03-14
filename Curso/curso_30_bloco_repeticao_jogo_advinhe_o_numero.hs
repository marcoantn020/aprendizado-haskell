import System.Random

main :: IO ()
main = do
        num <- randomRIO (1::Int, 50)
        adivinhar num

adivinhar num = do
                putStr "Digite um numero entre 1 e 50:: "
                n <- getLine
                if read n < num
                    then do
                        putStrLn "Dica: O numero é maior!"
                        adivinhar num
                    else if read n > num
                        then do
                            putStrLn "Dica: o numero é menor!"
                            adivinhar num
                        else do putStrLn ("Parabéns você acertou o numero " ++ show num)

