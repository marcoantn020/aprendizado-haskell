--let soma x y = x + y
-- soma 10 20

type Nome = String
type CPF = String
data Pessoa = Pessoa Nome CPF
                deriving (Show)

-- let pessoa = Pessoa "Marco" "11111"
-- Pessoa "Marco" "11111"