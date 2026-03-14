import Data.List

type Nome = String
type Linguagem = String
data Pessoa = Programador Nome Linguagem
                deriving (Ord, Eq, Show)

programador1 = Programador "Marco" "Java"
programador2 = Programador "Joao" "python"
programador3 = Programador "Leticia" "haskell"

lista = [programador1, programador2, programador3]

inicio = sort lista