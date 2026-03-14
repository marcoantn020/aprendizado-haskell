module Main where
import Data.Char (isDigit)

data Pessoa = Pessoa
  { pessoaId :: Int,
    nome :: String,
    idade :: Int
  }
  deriving (Show)

type Banco = [Pessoa]

main :: IO()
main = do
    putStrLn "== CRUD de Pessoas =="
    loop [] 1
    where
        loop :: Banco -> Int -> IO ()
        loop banco proximoId = do
            putStrLn ""
            putStrLn "Menu:"
            putStrLn "1 - Cadastrar pessoa"
            putStrLn "2 - Listar pessoas"
            putStrLn "3 - Atualizar pessoa"
            putStrLn "4 - Remover pessoa"
            putStrLn "5 - Sair"
            putStrLn "Escolha uma opção: "
            opcao <- getLine

            case opcao of
                "1" -> do
                    (novoBanco, novoProximoId) <- cadastrar banco proximoId
                    loop novoBanco novoProximoId
                "2" -> do
                    listar banco
                    loop banco proximoId
                "3" -> do
                    novoBanco <- atualizar banco
                    loop novoBanco proximoId
                "4" -> do
                    novoBanco <- remover banco
                    loop novoBanco proximoId
                "5" -> putStrLn "Saindo ... Até mais!"
                _ -> do
                    putStrLn "Opção inválida. Tente novamente"

-- =========================
-- FUNCOES DO CRUD
-- =========================

cadastrar :: Banco -> Int -> IO (Banco, Int)
cadastrar banco proximoId = do
    putStrLn ""
    putStrLn "--- Cadastro ---"
    putStr "Nome: "
    n <- getLine

    i <- lerInt "Idade: "

    let p = Pessoa {pessoaId = proximoId, nome = n, idade = i}
    putStrLn $ "Pessoa cadastrada com ID " ++ show proximoId
    return (banco ++ [p], proximoId + 1)

-------------------------------------------------------------------
listar :: Banco -> IO ()
listar banco = do
    putStrLn ""
    putStrLn "--- Lista de Pessoas ---"
    if null banco
        then putStrLn "Nenhuma pessoa cadastrada"
        else mapM_ printPessoa banco

-------------------------------------------------------------------
atualizar :: Banco -> IO Banco
atualizar banco = do
    putStrLn ""
    putStrLn "--- Atualizar ---"
    if null banco
        then do
            putStrLn "Não ha pessoas para atualizar"
            return banco
    else do
        idAlvo <- lerInt "Informe o ID da pessoa: "
        case encontrarPessoa idAlvo banco of
            Nothing -> do
                putStrLn "ID não encontrado"
                return banco
            Just p -> do
                putStrLn $ "Pessoa atual: " ++ resumoPessoa p
                putStrLn "Novo nome (enter para manter): "
                novoNome <- getLine
                novaIdade <- lerIntOpcional "Nova idade (enter para manter): "

                let nomeFinal = if null novoNome then nome p else novoNome
                let idadeFinal = case novaIdade of
                                    Just i  -> i
                                    Nothing -> idade p

                let pAtualizada = p { nome = nomeFinal, idade = idadeFinal }
                let novoBanco = substituirPessoa pAtualizada banco
                putStrLn "Pessoa atualizada!"
                return novoBanco

-------------------------------------------------------------------
remover :: Banco -> IO Banco
remover banco = do
    putStrLn ""
    putStrLn "--- Remover ---"
    if null banco
        then do
            putStrLn "Não há pessoas para remover"
            return banco
        else do
            idAlvo <- lerInt "Informe o ID da pessoa: "
            if existePessoa idAlvo banco
                then do
                    let novoBanco = filter (\p -> pessoaId p /= idAlvo) banco
                    putStrLn "Pessoa removida!"
                    return novoBanco
            else do
                putStrLn "ID não encontrado"
                return banco

-- =========================
-- FUNCOES AUXILIARES
-- =========================

printPessoa :: Pessoa -> IO ()
printPessoa p =
    putStrLn $ "ID: " ++ show(pessoaId p) ++ " | Nome: " ++ nome p ++ " | Idade: " ++ show (idade p)

resumoPessoa :: Pessoa -> String
resumoPessoa p = "ID: " ++ show(pessoaId p) ++ " | Nome: " ++ nome p ++ " | Idade: " ++ show (idade p)

encontrarPessoa :: Int -> Banco -> Maybe Pessoa
encontrarPessoa pid banco =
    case filter (\p -> pessoaId p == pid) banco of
        (p:_) -> Just p
        []    -> Nothing

existePessoa :: Int -> Banco -> Bool
existePessoa pid banco = any (\p -> pessoaId p == pid) banco

substituirPessoa :: Pessoa -> Banco -> Banco
substituirPessoa nova = map (\p -> if pessoaId p == pessoaId nova then nova else p)

lerInt :: String -> IO Int
lerInt msg = do
    putStr msg
    s <- getLine
    if not (null s) && all isDigit s
        then return (read s)
        else do
            putStrLn "Digite um numero válido"
            lerInt msg

lerIntOpcional :: String -> IO (Maybe Int)
lerIntOpcional msg = do
    putStr msg
    s <- getLine
    if null s
        then return Nothing
        else if all isDigit s
            then return (Just (read s))
        else do
            putStrLn "Digite um número válido ou precione enter"
            lerIntOpcional msg



