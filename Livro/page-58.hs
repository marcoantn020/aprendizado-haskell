-- Operador pipe (estilo Elixir/F#):
(|>) :: a -> (a -> b) -> b
x |> f = f x
infixl 0 |>


--------------------------------------------------------------------------------
-- 4.1) Média de [Double] usando foldl
media :: [Double] -> Maybe Double
media xs =
    let (soma, quantidad) = foldl(\(s, n) x -> (s + x, n + 1 )) (0, 0 :: Int) xs
    in if quantidad == 0 then Nothing else Just (soma / fromIntegral quantidad)

--------------------------------------------------------------------------------
-- 4.2) Recebe [String] e retorna só os palíndromos
ehPalindromo :: String -> Bool
ehPalindromo s = s == reverse s

palindromos :: [String] -> [String]
palindromos = filter ehPalindromo

--------------------------------------------------------------------------------
-- 4.3) Filtrar pares e ímpares de uma lista
filtrarPares :: [Int] -> [Int]
filtrarPares = filter even

filtrarImpares :: [Int] -> [Int]
filtrarImpares = filter odd

--------------------------------------------------------------------------------
-- 4.4) Filtrar números primos de uma lista
ehPrimo :: Int -> Bool
ehPrimo n
    | n < 2 = False
    | n == 2 = True
    | even n = False
    | otherwise = all (\d -> n `mod` d /= 0) [3,5..limite]
    where
        limite = floor (sqrt (fromIntegral n :: Double))

filtrarPrimos :: [Int] -> [Int]
filtrarPrimos = filter ehPrimo

--------------------------------------------------------------------------------
-- 4.5) Dobrar todos, eliminando múltiplos de 4
dobrarSemMultiplosDe4 :: [Int] -> [Int]
dobrarSemMultiplosDe4 xs = map (*2) (filter (\x -> x `mod` 4 /= 0) xs)

--------------------------------------------------------------------------------
-- 4.6) func recebe f :: String -> String e s :: String,
--      retorna reverse s concatenado com f s
fun :: (String -> String) -> String -> String
fun f s = reverse s ++ f s

--------------------------------------------------------------------------------
-- 4.7) Tipo Dia (dias da semana) e filtrar Terças
data Dia = Segunda | Terca | Quarta | Quinta | Sexta | Sabado | Domingo
    deriving (Eq, Show, Enum, Bounded)

filtrarTercas :: [Dia] -> [Dia]
filtrarTercas = filter (== Terca)

--------------------------------------------------------------------------------
-- 4.8) Tipo Dinheiro com valor e moeda (Real ou Dolar),
--      converter lista inteira para dólar (e outra para real),
--      e funções: filtrar, somar e contar dólares

data Moeda = Real | Dollar
    deriving(Eq, Show)

data Dinheiro = Dinheiro {
    valor :: Double
    ,moeda :: Moeda
} deriving (Eq, Show)

-- Vamos usar uma taxa (reaisPorDolar):
-- Ex: reaisPorDolar = 5.22 significa 1 USD = 5 BRL
paraDolar :: Double -> Dinheiro -> Dinheiro
paraDolar reaisPorDolar (Dinheiro valor Real) = Dinheiro (valor / reaisPorDolar) Dollar
paraDolar _              d@(Dinheiro _ Dollar) = d

paraReal :: Double -> Dinheiro -> Dinheiro
paraReal reaisPorDolar (Dinheiro valor Dollar) = Dinheiro (valor * reaisPorDolar) Real
paraReal _            d@(Dinheiro _ Real)      = d

converterListaParaDolar :: Double -> [Dinheiro] -> [Dinheiro]
converterListaParaDolar taxa = map (paraDolar taxa)

converterListaParaReal :: Double -> [Dinheiro] -> [Dinheiro]
converterListaParaReal taxa = map (paraReal taxa)

filtrarDolares :: [Dinheiro] -> [Dinheiro]
filtrarDolares = filter (\d -> moeda d == Dollar)

somarDolares :: [Dinheiro] -> Double
somarDolares = sum . map valor . filtrarDolares

contarDolares :: [Dinheiro] -> Int
contarDolares = length . filtrarDolares

--------------------------------------------------------------------------------
-- 4.9) Usando foldl, criar lambdas para:
-- a) Contar números negativos em [Int]
contarNegativos :: [Int] -> Int
contarNegativos = foldl (\acc x -> if x < 0 then acc + 1 else acc) 0

-- b) Contar letras 'P' em uma String
contarPs :: String -> Int
contarPs = foldl (\acc c -> if c == 'P' then acc + 1 else acc) 0

-- c) Contar Sábados em [Dia]
contarSabados :: [Dia] -> Int
contarSabados = foldl (\acc d -> if d == Sabado then acc + 1 else acc) 0

-- d) Somar dias a partir de [DiaSemana] usando auxiliar Dia -> Int
diaParaInt :: Dia -> Int
diaParaInt Segunda = 1
diaParaInt Terca   = 2
diaParaInt Quarta  = 3
diaParaInt Quinta  = 4
diaParaInt Sexta   = 5
diaParaInt Sabado  = 6
diaParaInt Domingo = 7

somarDias :: [Dia] -> Int
somarDias = foldl (\acc d -> acc + diaParaInt d) 0

--------------------------------------------------------------------------------
-- 4.10) Reescrever usando: (.), ($) e (|>)
-- 4.1 reescrito com |> e $

media' :: [Double] -> Maybe Double
media' xs =
    xs
    |> foldl (\(s, n) x -> (s + x, n + 1)) (0, 0 :: Int)
    |> (\(soma, quantidade) -> if quantidade == 0 then Nothing else Just (soma / fromIntegral quantidade))

-- 4.2 (.) e $
palindromos' :: [String] -> [String]
palindromos' = filter (\s -> s == reverse s)

-- 4.3 com (.) e $ e |>
filtrarPares' :: [Int] -> [Int]
filtrarPares' = filter even

filtrarImpares' :: [Int] -> [Int]
filtrarImpares' = filter odd

-- 4.4 com (.)
filtrarPrimos' :: [Int] -> [Int]
filtrarPrimos' = filter ehPrimo

-- 4.5 com composição e $
dobrarSemMultiplosDe4' :: [Int] -> [Int]
dobrarSemMultiplosDe4' = map (*2) . filter (\x -> x `mod` 4 /= 0)

-- 4.6 com $
func' :: (String -> String) -> String -> String
func' f s = reverse s ++ (f $ s)

-- 4.7 (.)
filtrarTercas' :: [Dia] -> [Dia]
filtrarTercas' = filter (== Terca)

-- 4.8 usando (.) e $
filtrarDolares' :: [Dinheiro] -> [Dinheiro]
filtrarDolares' = filter ((== Dollar) . moeda)

somarDolares' :: [Dinheiro] -> Double
somarDolares' = sum . map valor . filtrarDolares'

contarDolares' :: [Dinheiro] -> Int
contarDolares' = length . filtrarDolares'

-- 4.9 exemplos com |>
contarNegativos' :: [Int] -> Int
contarNegativos' xs =
  xs |> foldl (\acc x -> if x < 0 then acc + 1 else acc) 0




