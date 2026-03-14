import System.IO
import System.IO.Error
import Control.Exception
import Text.Read (Lexeme(Char))
import System.Process (system)
import Control.Concurrent (threadDelay)
import Data.List
import Data.Function

-- definicao de tipos
type Jogadores = [Jogador]
type Nome = String
type Pontuacao = Int
type Vez = Int
type Tabela = String

data Jogador = Jogador Nome Pontuacao
            deriving (Show, Read)

-- iniciar o programa
main :: IO()
main = catch lerArquivo tratarErro
        where
            lerArquivo = do
            {
                arq <- openFile "/home/marco/projects/Curso/velha.txt" ReadMode;
                dados <- hGetLine arq;
                hClose arq;
                menu (read dados);
                return ();
            }
            tratarErro erro = if isDoesNotExistError erro then do
            {
                arq <- openFile "/home/marco/projects/Curso/velha.txt" WriteMode;
                hPutStrLn arq "[]";
                hClose arq;
                menu [];
                return ();
            }
            else ioError erro;

-- exibir menu
menu :: Jogadores -> IO Jogadores
menu dados = do
                system "clear"
                putStrLn "---------------------- Jogo da Velha ----------------------"
                putStrLn "\nDigite 1 para cadastrar jogador."
                putStrLn "Digite 2 para jogar."
                putStrLn "Digite 3 para visualizar ranking."
                putStrLn "Digite 0 para sair."
                putStr "Opcao:: "
                op <- getChar
                getChar -- descarta o enter
                executeOption dados op

executeOption :: Jogadores -> Char -> IO Jogadores
executeOption dados '1' = cadastrarJogador dados
executeOption dados '2' = preparaJogo dados
executeOption dados '3' = do
                            putStrLn "\nRanking dos jogadores\n"
                            if null dados then do
                                putStrLn "Nao existe jogadores cadastrados"
                                getChar
                                menu dados
                            else do
                                exibirRank (reverse (ordenar dados))
                                putStrLn "Aperte <Enter> para voltar ao menu."
                                getChar
                                menu dados
executeOption dados '0' = do
                            putStrLn "\nSaindo ..."
                            return dados
executeOption dados _ = do
                    putStrLn "Opcao invalida! tente novamente...."
                    threadDelay (4 * 1000000)
                    menu dados

getString :: String -> IO String
getString str = do
                    putStr str
                    getLine

existeJogador :: Jogadores -> String -> Bool
existeJogador [] _ = False
existeJogador ((Jogador n p):xs) nome
                    | n == nome = True
                    | otherwise = existeJogador xs nome

cadastrarJogador :: Jogadores -> IO Jogadores
cadastrarJogador dados = do
                            nome <- getString "\nDigite o nome do jogador:: "
                            if existeJogador dados nome then do
                                putStrLn "Esse nome ja existe, escolha outro"
                                putStr "Aperte <Enter> para continuar..."
                                getChar
                                cadastrarJogador dados
                            else do
                                arq <- openFile "/home/marco/projects/Curso/velha.txt" WriteMode;
                                hPrint arq (Jogador nome 0:dados)
                                hClose arq
                                putStrLn ("Usuario " ++ nome ++ " cadastrado com sucesso.")
                                putStr "Aperte <Enter> para continuar..."
                                getChar
                                menu (Jogador nome 0:dados)

preparaJogo :: Jogadores -> IO Jogadores
preparaJogo dados = do
                    jogador1 <- getString "\nDigite o nome do primeiro jogador:: "
                    if not (existeJogador dados jogador1) then do
                        putStrLn "Esse jogador não existe."
                        putStr "Aperte <Enter> para continuar..."
                        getChar
                        menu dados
                    else do
                        jogador2 <- getString "\nDigite o nome do segundo jogador:: "
                        if not (existeJogador dados jogador2) then do
                            putStrLn "Esse jogador não existe."
                            putStr "Aperte <Enter> para continuar..."
                            getChar
                            menu dados
                        else novoJogo dados jogador1 jogador2

novoJogo :: Jogadores -> Nome -> Nome -> IO Jogadores
novoJogo dados jogador1 jogador2 = if jogador1 == jogador2
    then do
        putStrLn "\nnao pode começar o jogo pois os jogador1 eh o mesmo que o jogador2."
        putStr "Aperte <Enter> para continuar..."
        getChar
        menu dados
    else do
        putStrLn ("\nIniciando o jogo " ++ jogador1 ++ " vs " ++ jogador2)
        putStrLn "Os quadrados que possuem numeros nao estao marcados!"
        putStrLn (jogador1 ++ " sera o [x]")
        putStrLn (jogador2 ++ " sera a [o]")
        putStrLn "Vamos la."
        rodarJogo dados ['1','2','3','4','5','6','7','8','9'] jogador1 jogador2 0
                                            {-
                                                ['1','2','3','4','5','6','7','8','9']

                                                1 | 2 | 3
                                              -------------
                                                4 | 5 | 6
                                              -------------
                                                7 | 8 | 9
                                            -}

rodarJogo :: Jogadores -> Tabela -> Nome -> Nome -> Vez -> IO Jogadores
rodarJogo dados tabela jogador1 jogador2 vez = do
    putStrLn $ "\n" ++ unlines
        [ show (head tabela) ++ " | " ++ show (tabela !! 1) ++ " | " ++ show (tabela !! 2)
        , "---------------"
        , show (tabela !! 3) ++ " | " ++ show (tabela !! 4) ++ " | " ++ show (tabela !! 5)
        , "---------------"
        , show (tabela !! 6) ++ " | " ++ show (tabela !! 7) ++ " | " ++ show (tabela !! 8)
        ]

    if venceuJogador1 tabela then do
        putStrLn ("Parabens " ++ jogador1 ++ ", voce venceu!!")
        arqWrite <- openFile "/home/marco/projects/Curso/velha.txt" WriteMode;
        hPrint arqWrite (atualizaPontuacao dados jogador1)
        hClose arqWrite

        arqRead <- openFile "/home/marco/projects/Curso/velha.txt" ReadMode;
        content <- hGetLine arqRead
        hClose arqRead

        putStr "Aperte <Enter> para continuar..."
        getChar
        menu (read content)
    else do
        if venceuJogador2 tabela then do
            putStrLn ("Parabens " ++ jogador2 ++ ", voce venceu!!")
            arqWrite <- openFile "/home/marco/projects/Curso/velha.txt" WriteMode;
            hPrint arqWrite (atualizaPontuacao dados jogador2)
            hClose arqWrite

            arqRead <- openFile "/home/marco/projects/Curso/velha.txt" ReadMode;
            content <- hGetLine arqRead
            hClose arqRead

            putStr "Aperte <Enter> para continuar..."
            getChar
            menu (read content)
        else do
            if null ("123456789" `intersect` tabela ) then do
                putStrLn "Deu empate!"
                putStr "Aperte <Enter> para continuar..."
                getChar
                menu dados
            else do
                if vez == 0 then do
                    putStr (jogador1 ++ " eh a sua vez! onde voce quer marcar? ")
                    op <- getChar
                    getChar
                    if op `notElem` "123456789" then do
                        putStrLn "\n opcao invalida, aperte <Enter> para continuar..."
                        getChar
                        rodarJogo dados tabela jogador1 jogador2 0
                    else
                        if op `notElem` tabela then do
                            putStrLn "\n Essa opcao ja foi marcada, aperte <Enter> para escolher outra"
                            getChar
                            rodarJogo dados tabela jogador1 jogador2 0
                        else
                            rodarJogo dados (obterNovaTabela tabela vez op) jogador1 jogador2 1
                else do
                    putStr (jogador2 ++ " eh a sua vez! onde voce quer marcar? ")
                    op <- getChar
                    getChar
                    if op `notElem` "123456789" then do
                        putStrLn "\n opcao invalida, aperte <Enter> para continuar..."
                        getChar
                        rodarJogo dados tabela jogador1 jogador2 1
                    else
                        if op `notElem` tabela then do
                            putStrLn "\n Essa opcao ja foi marcada, aperte <Enter> para escolher outra"
                            getChar
                            rodarJogo dados tabela jogador1 jogador2 1
                        else
                            rodarJogo dados (obterNovaTabela tabela vez op) jogador1 jogador2 0


obterNovaTabela :: Tabela -> Vez -> Char -> Tabela
obterNovaTabela (x:xs) vez op
                    | x == op && vez == 0 = 'X' : xs
                    | x == op && vez == 1 = 'O' : xs
                    | otherwise = x:obterNovaTabela xs vez op


{-
            1 | 2 | 3
            ---------
            4 | 5 | 6
            ---------
            7 | 8 | 9
-}
venceuJogador1 :: Tabela -> Bool
venceuJogador1 tabela
                | head tabela == 'X' && tabela !! 1 == 'X' && tabela !! 2 == 'X' = True
                | tabela !! 3 == 'X' && tabela !! 4 == 'X' && tabela !! 5 == 'X' = True
                | tabela !! 6 == 'X' && tabela !! 7 == 'X' && tabela !! 8 == 'X' = True
                | head tabela == 'X' && tabela !! 3 == 'X' && tabela !! 6 == 'X' = True
                | tabela !! 1 == 'X' && tabela !! 4 == 'X' && tabela !! 7 == 'X' = True
                | tabela !! 2 == 'X' && tabela !! 5 == 'X' && tabela !! 8 == 'X' = True
                | head tabela == 'X' && tabela !! 4 == 'X' && tabela !! 8 == 'X' = True
                | tabela !! 2 == 'X' && tabela !! 4 == 'X' && tabela !! 6 == 'X' = True
                | otherwise = False

venceuJogador2 :: Tabela -> Bool
venceuJogador2 tabela
                | head tabela == 'O' && tabela !! 1 == 'O' && tabela !! 2 == 'O' = True
                | tabela !! 3 == 'O' && tabela !! 4 == 'O' && tabela !! 5 == 'O' = True
                | tabela !! 6 == 'O' && tabela !! 7 == 'O' && tabela !! 8 == 'O' = True
                | head tabela == 'O' && tabela !! 3 == 'O' && tabela !! 6 == 'O' = True
                | tabela !! 1 == 'O' && tabela !! 4 == 'O' && tabela !! 7 == 'O' = True
                | tabela !! 2 == 'O' && tabela !! 5 == 'O' && tabela !! 8 == 'O' = True
                | head tabela == 'O' && tabela !! 4 == 'O' && tabela !! 8 == 'O' = True
                | tabela !! 2 == 'O' && tabela !! 4 == 'O' && tabela !! 6 == 'O' = True
                | otherwise = False

atualizaPontuacao :: Jogadores -> Nome -> Jogadores
atualizaPontuacao ((Jogador nome pontuacao):xs) vencedor
                        | nome == vencedor = Jogador nome (pontuacao + 1) : xs
                        | otherwise = Jogador nome pontuacao:atualizaPontuacao xs vencedor

ordenar :: Jogadores -> Jogadores
ordenar dados = sortBy (compare `on` getPontuacao) dados

exibirRank :: Jogadores -> IO ()
exibirRank [] = return ()
exibirRank (x:xs) = do
        putStrLn (getNome x ++ " possui " ++ show (getPontuacao x) ++ " pontos")
        exibirRank xs

getNome :: Jogador -> Nome
getNome (Jogador nome _) = nome

getPontuacao :: Jogador -> Pontuacao
getPontuacao (Jogador _ pontuacao) = pontuacao