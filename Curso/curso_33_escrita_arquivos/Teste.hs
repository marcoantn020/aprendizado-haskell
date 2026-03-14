import System.IO

escrever :: IO ()
escrever = do
                let path = "/home/marco/projects/Curso/curso_33_escrita_arquivos/teste-2.txt"
                writeFile path "Aprendendo Haskell"
                putStrLn "Escrita feita com sucesso!"


ler :: IO ()
ler = do
            let path = "/home/marco/projects/Curso/curso_33_escrita_arquivos/teste-2.txt"
            line <- readFile path
            putStrLn line

escrevernoFinal :: IO ()
escrevernoFinal = do
                        let path = "/home/marco/projects/Curso/curso_33_escrita_arquivos/teste-2.txt"
                        appendFile path "\nHaskel é legal"
                        putStrLn "Escrita feita com sucesso!"
