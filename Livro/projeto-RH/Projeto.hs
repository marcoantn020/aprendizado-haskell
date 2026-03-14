module Projeto where

-- funcionalidades implementadas previamente
data Projeto = Projeto
  { nomeProjeto :: String,
    budget :: Double,
    envolvidos :: [Int]
  }
  deriving (Show)

class ToJSON a where
    toJSON :: a -> String

instance ToJSON Pessoa where
    toJSON p =
         "{nome: \""
           ++ nome p
           ++ "\", cargo: \""
           ++ show (cargo p)
           ++ "\", salario: \""
           ++ show (verSalario p)
           ++ "\"}"

instance ToJSON Projeto where
  toJSON p =
    "{nome: \""
      ++ nomeProjeto p
      ++ "\", orçamento: \""
      ++ show (budget p)
      ++ "\", envolvidos: "
      ++ show (envolvidos p)
      ++ "}"

instance Monoid Projeto where
    mempty = []
    mappend (Projeto nome1 budget1 envolvidos1) (Projeto nome2 budget2 envolvidos2) =
        (Projeto nome1 ++ ", " ++ nome2) (Projeto budget1 + budget2) (envolvidos1 ++ envolvidos2)



data Cargo
  = Estagiario
  | Programador
  | Coordenador
  | Gerente
  deriving (Show)

data Pessoa = Pessoa
  { cargo :: Cargo,
    nome :: String
  }
  deriving (Show)

-- Pipe operator: aplica o valor à função
(|>) :: a -> (a -> b) -> b
x |> f = f x

verSalario :: Pessoa -> Double
verSalario (Pessoa Estagiario _) = 1500
verSalario (Pessoa Programador _) = 5750.15
verSalario (Pessoa Coordenador _) = 8000
verSalario (Pessoa Gerente _) = 10800.20

verFolha :: Pessoa -> String
verFolha p =
  "{nome: \""
    ++ nome p
    ++ "\", cargo: \""
    ++ show (cargo p)
    ++ "\", salario: \""
    ++ show (verSalario p)
    ++ "\"}"

promover :: Pessoa -> Pessoa
promover (Pessoa Estagiario nome) = Pessoa Programador nome
promover (Pessoa Programador nome) = Pessoa Coordenador nome
promover (Pessoa Coordenador nome) = Pessoa Gerente nome
promover (Pessoa _ nome) = Pessoa Gerente nome

contratarInicial :: String -> Pessoa
contratarInicial = Pessoa Estagiario

mediaSalarial :: [Pessoa] -> Double
mediaSalarial [] = 0
mediaSalarial ps = foldl calculo 0 ps / fromIntegral (length ps)
  where
    calculo salario pessoa = salario + verSalario pessoa

contratarVariosEstagiarios :: [String] -> [Pessoa]
contratarVariosEstagiarios = map contratarInicial

rotinaPromocao :: Pessoa -> String
rotinaPromocao p =
  p
    |> promover
    |> verFolha
