main :: IO ()
main = do
        let nome = "Marco"
        putStrLn $ "Nome: " ++ nome
        putStrLn (show $ 1 + 1) -- o operador dolar evita o uso dos parentes