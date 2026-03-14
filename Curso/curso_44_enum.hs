
data Dia = Domingo
            | Segunda
            | Terca
            | Quarta
            | Quinta
            | Sexta
            | Sabado
            deriving (Eq, Show)

dia :: Int -> Dia
dia num
        | num == 1 = Domingo
        | num == 2 = Segunda
        | num == 3 = Terca
        | num == 4 = Quarta
        | num == 5 = Quinta
        | num == 6 = Sexta
        | num == 7 = Sabado
        | otherwise = error "Informe o dia de 1 a 7"