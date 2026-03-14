import System.IO

escrever :: IO ()
escrever = do
                let path = "/home/marco/projects/Curso/curso_33_escrita_arquivos/"
                arq <- openFile (path ++ "teste.txt") AppendMode
                hPutStrLn arq "Escrita no arquivo 4"
                putStrLn "Escrita realizada com sucesso."
                hFlush arq
                hClose arq

readMyFile :: IO ()
readMyFile = do
            let path = "/home/marco/projects/Curso/curso_33_escrita_arquivos/teste.txt"
            arq <- openFile path ReadMode
            line <- hGetContents arq
            putStrLn "============= lendo linhas do arquivo ============="
            putStrLn line
            hClose arq