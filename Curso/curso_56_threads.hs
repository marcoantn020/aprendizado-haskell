import Control.Concurrent

obterFatores :: Int -> [Int]
obterFatores num = [ x | x <- [1..num -1], mod num x == 0]

ehPerfeito :: Int -> Bool
ehPerfeito num
               | sum (obterFatores num) == num = True
               | otherwise = False

obterListaPerfeitos :: Int -> [Int]
obterListaPerfeitos num = [x | x <- [1..num], ehPerfeito x]

main = do
        -- forkIO recebe um IO () e retorna um IO Thread
        -- inicia uma nova thread
        forkIO $ do {
            putStrLn "Obtendo todos os numeros perfeitos ate 10 mil.";
            putStrLn $ "numeros perfeitos: " ++ show (obterListaPerfeitos 10000);
            putStrLn "Acabou de obter os numeros perfeitos";
        }

        forkIO $ do {
            -- suspende a execu~]ao da thread por 3 segundos
            threadDelay 3000000;
            putStrLn "\nExecutando outra thread";
        }
        threadDelay 10000000;
        putStrLn "Fim"
