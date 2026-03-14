type Linguagem = String
type Universidade = String
type Nome = String

data Pessoa = Programador Nome Linguagem | Aluno Nome Universidade
                deriving(Show)

programador = Programador "Marco" "Haskell"
aluno = Aluno "Marco" "FIAP"

isProgramador :: Pessoa -> Bool
isProgramador (Programador _ _) = True
isProgramador _ = False

isAluno :: Pessoa -> Bool
isAluno (Aluno _ _) = True
isAluno _ = False