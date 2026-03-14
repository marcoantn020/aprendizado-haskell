--Adenina   -> A
--Citosiana -> C
--Guanina   -> G
--Timina    -> T

countDna :: Char -> String -> Int
countDna c [] = 0
countDna c (x:xs)
                    | c == x = 1 + countDna c xs
                    | otherwise = countDna c xs


main :: IO ()
main = do
        putStr "Digite a sequencia de DNA:: "
        dna <- getLine
        putStrLn ("Adenina: " ++ show (countDna 'A' (show dna)))
        putStrLn ("Citosiana: " ++ show (countDna 'C' (show dna)))
        putStrLn ("Guanina: " ++ show (countDna 'G' (show dna)))
        putStrLn ("Timina: " ++ show (countDna 'T' (show dna)))






