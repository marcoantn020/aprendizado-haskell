concate :: [a] -> [a] -> [a]
concate [] y = y
concate x [] = x
concate (x:xs) y = x : concate xs y

----------------------------------
inverter :: [a] -> [a]
inverter [] = []
inverter (x:xs) = inverter xs ++ [x]

----------------------------------
geraListaDesc :: Int -> [Int]
geraListaDesc 0 = []
geraListaDesc x =  x : geraListaDesc (x - 1)
--geraLista x = [1..x]
----------------------------------

geraListaCres :: Int -> [Int]
geraListaCres 0 = []
geraListaCres x = inverter (geraListaDesc x)
----------------------------------
somaLista :: [Int] -> Int
somaLista [] = 0
somaLista (x:xs) = somaLista xs + x

--___________________________
geraListaNumerosPares :: Int -> [Int]
geraListaNumerosPares x = [n | n <- geraListaCres x, mod n 2 == 0]

----------------------------------
type Pessoa = String
type Carro = String
type Idade = Int
type Registro = (Pessoa, Carro, Idade)
type BancoDeDados = [Registro]

bd :: BancoDeDados
bd = [("Joao","Camaro",20),("Maria", "Fusca",30)]

getName :: Registro -> Pessoa
getName (n,_,_) = n

getCars :: BancoDeDados -> [Carro]
getCars [] = []
getCars ((_,carro,_):xs) = carro : getCars xs





