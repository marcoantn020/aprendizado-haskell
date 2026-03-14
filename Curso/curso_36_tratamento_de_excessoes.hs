import System.IO
import Control.Exception
import System.IO.Error

ler :: IO ()
ler = do
        {catch lerArquivo tratarErro;}
        where
            lerArquivo :: IO ()
            lerArquivo = do
            {
                conteudo <- readFile "teste.txt";
                return (read conteudo)
            }
            tratarErro erro = if isDoesNotExistError erro
                then do
            {
                putStrLn "Exception: arquivo não existe.";
                -- tratr a exception
            }
            else ioError erro

--codigo enxuto
--ler :: IO ()
--ler = catch lerArquivo tratarErro
--  where
--    lerArquivo :: IO ()
--    lerArquivo = do
--      conteudo <- readFile "teste.txt"
--      putStrLn conteudo
--
--    tratarErro :: IOError -> IO ()
--    tratarErro erro =
--      if isDoesNotExistError erro
--        then putStrLn "Exception: arquivo não existe."
--        else throwIO erro