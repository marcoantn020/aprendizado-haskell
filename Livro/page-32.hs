import Data.Bits (Bits(xor))
import Control.Monad (ap)

-- =========================================
-- 3.1) Pergunta
-- =========================================

data Pergunta = Sim | Nao deriving (Show, Eq)

perguntass :: [Pergunta]
perguntass = [Nao, Nao, Sim,Nao,Sim, Sim, Nao]

pergunta :: Pergunta -> Int
pergunta Sim = 1
pergunta Nao = 0

listaPergunta :: [Pergunta] -> [Int]
listaPergunta ps = [pergunta  p | p <- ps]

and' :: Pergunta -> Pergunta -> Pergunta
and' Sim Sim = Sim
and' _ _     = Nao

or' :: Pergunta -> Pergunta -> Pergunta
or' Nao Nao = Nao
or' _ _      = Sim

not' :: Pergunta -> Pergunta
not' Sim = Nao
not' Nao = Sim

-- =========================================
-- 3.2) Temperatura (tag + valor double)
-- =========================================
data Temperatura = Celsius | Fahrenheit | Kelvin
                deriving (Eq, Show)

converterCelsius :: Double -> Temperatura -> Double
converterCelsius v Celsius    = v
converterCelsius v Fahrenheit = (v - 32) * (5/9)
converterCelsius v Kelvin     = v - 273.15

converterKelvin :: Double -> Temperatura -> Double
converterKelvin v Kelvin     = v
converterKelvin v Fahrenheit = (v - 32) * (5/9) + 273.15
converterKelvin v Celsius    = v + 273.15

converterFahrenheit :: Double -> Temperatura -> Double
converterFahrenheit v Fahrenheit = v
converterFahrenheit v Celsius    = v * (9/5) + 32
converterFahrenheit v Kelvin     = (v - 273.15) * (9/5) + 32

-- =========================================
-- 3.3) Pedra, Papel, Tesoura
-- =========================================
data Jokenpo = Pedra | Papel | Tesoura
                deriving (Eq, Show)

data Resultado = Vence Jokenpo | Empate

vencedor :: Jokenpo -> Jokenpo -> Resultado
vencedor valor1 valor2
  | valor1 == valor2 = Empate
vencedor Pedra Tesoura   = Vence Pedra
vencedor Tesoura Papel   = Vence Tesoura
vencedor Papel Pedra     = Vence Papel

-- =========================================
-- 3.4) Remove vogais (maiúsculas e minúsculas) com list comprehension
-- =========================================
semVogais :: String -> String
semVogais palavra = [letra | letra <- palavra, letra `notElem` "aeiouAEIOU" ]

-- =========================================
-- 3.5) Conversão imperial <-> metros
-- =========================================

data Imperial = Inch | Yard | Foot
    deriving (Eq, Show)

parametros :: Imperial -> Double
parametros Inch = 0.0254
parametros Yard = 0.9144
parametros Foot = 0.3048

converterMetros :: Imperial -> Double -> Double
converterMetros unidade valor = valor * parametros unidade

converterImperial :: Double -> Imperial -> Double
converterImperial valor unidade = valor / parametros unidade

-- =========================================
-- 3.6) Tipo Mes + funções
-- =========================================
data Mes = Janeiro | Fevereiro | Marco | Abril | Maio | Junho | Julho | Agosto | Setembro | Outubro | Novembro | Dezembro
    deriving (Eq, Show, Enum, Bounded)

checaFim :: Mes -> Int
checaFim Janeiro   = 31
checaFim Fevereiro = 28
checaFim Marco     = 31
checaFim Abril     = 30
checaFim Maio      = 31
checaFim Junho     = 30
checaFim Julho     = 31
checaFim Agosto    = 31
checaFim Setembro  = 30
checaFim Outubro   = 31
checaFim Novembro  = 30
checaFim Dezembro  = 31

proximo :: Mes -> Mes
proximo Dezembro = Janeiro
proximo mes      = succ mes

data Hemisferio = Norte | Sul
    deriving (Eq, Show)

data Estacao = Primavera | Verao | Outono | Inverno
    deriving (Eq, Show)

-- Hemisfério Sul (padrão - Brasil, meteorológico):
-- Verão: Dez-Jan-Fev
-- Outono: Mar-Abr-Mai
-- Inverno: Jun-Jul-Ago
-- Primavera: Set-Out-Nov
estacao :: Hemisferio -> Mes -> Estacao
estacao Sul mes = case mes of
    Dezembro  -> Verao
    Janeiro   -> Verao
    Fevereiro -> Verao

    Marco     -> Outono
    Abril     -> Outono
    Maio      -> Outono

    Junho     -> Inverno
    Julho     -> Inverno
    Agosto    -> Inverno

    Setembro  -> Primavera
    Outubro   -> Primavera
    Novembro  -> Primavera

-- Hemisfério Norte: invertido em relação ao Sul
estacao Norte mes = case estacao Sul mes of
  Verao     -> Inverno
  Inverno   -> Verao
  Primavera -> Outono
  Outono    -> Primavera

-- =========================================
-- 3.7) Palíndromo
-- =========================================
palindromo :: String -> Bool
palindromo str = str == reverse str

-- =========================================
-- 3.8) Elimina: pares, ímpares múltiplos de 7 e negativos; retorna em ordem reversa
-- =========================================
filtraReverso :: [Int] -> [Int]
filtraReverso xs = reverse [x | x <- xs, x >= 0, not (even x), not (odd x && x `mod` 7 == 0)]

-- =========================================
-- 3.9) Recebe 3 strings e retorna tupla com cada uma reversa
-- =========================================
reverteStr :: String -> String -> String -> (String, String, String)
reverteStr a b c = (reverse a, reverse b, reverse c)


-- =========================================
-- 3.10) revNum: primeiras n letras reversas, resto normal
-- =========================================
revNum :: Int -> String -> String
revNum numero str =  reverse (take numero str) ++ drop numero str

-- =========================================
-- 3.11) Binario + Funcao + aplicar
-- =========================================
data Binario = Zero | Um
    deriving (Eq, Show)

data Funcao = Soma2 | Maior | Menor | Mult2
    deriving (Eq, Show)

toInt :: Binario -> Int
toInt Zero = 0
toInt Um   = 1

fromInt :: Int -> Binario
fromInt x
        | mod x 2 == 0 = Zero
        | otherwise      = Um

aplicar :: Funcao -> Binario -> Binario -> Binario
aplicar Soma2 a b = fromInt (toInt a + toInt b)
aplicar Mult2 a b = fromInt (toInt a * toInt b)
aplicar Maior a b = if toInt a >= toInt b then a else b
aplicar Menor a b = if toInt a <= toInt b then a else b

-- =========================================
-- 3.12) binList (list comprehension): soma Um em cada e converte para Int
-- Ex.: [Um, Zero, Zero, Um, Zero] -> [0,1,1,0,1]
-- =========================================
binList :: [Binario] -> [Int]
binList xs = [toInt $ aplicar Soma2 x Um | x <- xs]

-- =========================================
-- 3.13) Metros (dimensão, valor) + MetragemInvalida + áreas
-- =========================================

data Metros = Metros Int Double | MetragemInvalida
    deriving (Eq, Show)

areaQuadrado :: Metros -> Metros
areaQuadrado (Metros 1 lado) = Metros 2 (lado * lado)
areaQuadrado _             = MetragemInvalida

areaRetangulo :: Metros -> Metros -> Metros
areaRetangulo (Metros 1 ladoA) (Metros 1 ladoB) = Metros 2 $ ladoA * ladoB
areaRetangulo _ _                               = MetragemInvalida

-- area da superfice do cubo: 6 * lado (dimensao 2)
areaCubo :: Metros -> Metros
areaCubo (Metros 1 lado) = Metros 2 (6 * lado * lado)
areaCubo _               = MetragemInvalida

-- =========================================
-- 3.14) Valido + isNomeValido
-- =========================================
data Valido = SimV String | NaoV
    deriving (Eq, Show)

ehNomeValido :: String -> Valido
ehNomeValido ""  = NaoV
ehNomeValido str = SimV str

-- =========================================
-- 3.15) (assumido) Record syntax + tipo com parâmetro: conversão SI <-> Imperial
-- =========================================
data UnidadeSI = MetrosSI | CentimetrosSI | QuilometrosSI
    deriving (Eq, Show)

siParaMetros :: UnidadeSI -> Double -> Double
siParaMetros MetrosSI v      = v
siParaMetros CentimetrosSI v = v / 100
siParaMetros QuilometrosSI v = v / 1000

metrosParaSI :: UnidadeSI -> Double -> Double
metrosParaSI MetrosSI v      = v
metrosParaSI CentimetrosSI v = v * 100
metrosParaSI QuilometrosSI v = v /1000

data Medida unidade = Medida {
    valor   :: Double,
    unidade :: unidade
} deriving (Eq, Show)

converterSIParaImperial :: Medida UnidadeSI -> Imperial -> Medida Imperial
converterSIParaImperial (Medida v u) uniImp =
  let m = siParaMetros u v
  in Medida (converterImperial m uniImp) uniImp

converterImperialParaSI :: Medida Imperial -> UnidadeSI -> Medida UnidadeSI
converterImperialParaSI (Medida v uImp) uniSI =
  let m = converterMetros uImp v
  in Medida (metrosParaSI uniSI m) uniSI

-- =========================================
-- 3.16) Numero + dividir
-- =========================================
data Numero = Ok Double | ErrorN String
    deriving (Eq, Show)

dividir :: Numero -> Numero -> Numero
dividir (ErrorN e) _  = ErrorN e
dividir _ (ErrorN e)  = ErrorN e
dividir (Ok _) (Ok 0) = ErrorN "Divisão por zero"
dividir (Ok a) (Ok b) = Ok $ a /b

-- =========================================
-- 3.17) Cripto + encriptar/decriptar
-- =========================================
data Cripto = Mensagem String
              | Cifrado String
              | ErroC String
              deriving (Eq, Show)

encriptar :: Cripto -> Cripto
encriptar (Mensagem str) = Cifrado [succ letra | letra <- str]
encriptar (Cifrado _)    = ErroC "Não foi possivel encriptar: ja esta cifrado"
encriptar (ErroC e)      = ErroC e

decriptar :: Cripto -> Cripto
decriptar (Cifrado str) = Mensagem [pred letra | letra <- str]
decriptar (Mensagem _)  = ErroC "Nao foi possivel descripar: ja eh uma mensagem"
decriptar (ErroC e)     = ErroC e

-- =========================================
-- 3.18) encriptarTodos
-- =========================================
encriptarTodos :: [Cripto] -> [Cripto]
encriptarTodos xs = [encriptar letra | letra <- xs]

-- =========================================
-- 3.19) Câmbio + Moeda (record syntax) + conversão
-- =========================================
data Cambio = Euro | Real | Dollar
    deriving (Eq, Show)

data Moeda = Moeda {
    valorMonetario :: Double,
    cambioAtual    :: Cambio
} deriving (Eq, Show)

-- Taxas (exemplo). Ajuste para as taxas do seu dia:
-- Aqui: 1 Real = 1.0 BRL, 1 Dollar = 5.22 BRL, 1 Euro = 6.18 BRL
taxaEmBRL :: Cambio -> Double
taxaEmBRL Real   = 1.0
taxaEmBRL Dollar = 5.22
taxaEmBRL Euro   = 6.18

paraBRL :: Moeda -> Double
paraBRL (Moeda valor cambio) = valor * taxaEmBRL cambio

deBRL :: Double -> Cambio -> Double
deBRL brl cambio = brl / taxaEmBRL cambio

converterCambio :: Moeda -> Cambio -> Moeda
converterCambio moeda cambioDestino =
    let brl = paraBRL moeda
    in Moeda { valorMonetario = deBRL brl cambioDestino, cambioAtual = cambioDestino }

-- =========================================
-- 3.20) converterTodosReal usando list comprehension
-- =========================================

converterTodosReal :: [Moeda] -> [Moeda]
converterTodosReal ms = [converterCambio m Real | m <- ms]


-- =========================================
-- 3.21) maxMoeda: máximo absoluto do campo val (sem converter), usando maximum
-- =========================================

maxMoeda :: [Moeda] -> Double
maxMoeda ms = maximum [abs (valorMonetario m) | m <- ms]













