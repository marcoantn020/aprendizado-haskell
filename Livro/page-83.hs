import Data.Semigroup (Semigroup (..))

--------------------------------------------------------------------------------
-- 5.1) TipoProduto, Produto e Monoid para Produto

data TipoProduto
  = Escritorio
  | Informatica
  | Livro
  | Filme
  | Total
  deriving (Eq, Show)

data Produto
    = Produto {valor :: Double, tipo :: TipoProduto}
    | Nada
    deriving (Eq, Show)

instance Semigroup Produto where
    (<>) :: Produto -> Produto -> Produto
    Nada <> p = p
    (Produto valor1 _) <> (Produto valor2 _) = Produto (valor1 + valor2) Total

instance Monoid Produto where
    mempty :: Produto
    mempty = Nada

--------------------------------------------------------------------------------
-- 5.2) totalGeral: lista de produtos -> preço total usando o monóide anterior
totalGeral :: [Produto] -> Double
totalGeral products =
    case mconcat products of
        Nada            -> 0
        Produto valor _ -> valor

--------------------------------------------------------------------------------
-- 5.3) Min: tipo, Monoid e expressão
newtype Min = Min { getMin :: Int }
    deriving (Eq, Ord, Show)

instance Semigroup Min where
    (<>) :: Min -> Min -> Min
    Min a <> Min b = Min (min a b)

instance Monoid Min where
    mempty :: Min
    mempty = Min maxBound

expressao :: Min
expressao = Min (-32) <> Min (-34) <> Min (-32)

--------------------------------------------------------------------------------
-- 5.4) minAll
minAll :: [Min] -> Min
minAll = mconcat

--------------------------------------------------------------------------------
-- 5.5) Paridade e typeclass ParImpar
data Paridade = Par | Impar
    deriving (Eq, Show)

class ParImpar a where
    decide :: a -> Paridade

instance ParImpar Int where
    decide n = if even n then Par else Impar

instance ParImpar [a] where
    decide xs = if even (length xs) then Par else Impar

instance ParImpar Bool where
    decide False = Par
    decide True  = Impar

--------------------------------------------------------------------------------
-- 5.6) Max: tipo, Monoid, expressão e maxAll
newtype Max = Max { getMax :: Int }
    deriving (Eq, Ord, Show)

instance Semigroup Max where
    (<>) :: Max -> Max -> Max
    Max a <> Max b = Max (max a b)

instance Monoid Max where
    mempty :: Max
    mempty = Max minBound

expressao' :: Max
expressao' = Max 10 <> Max 13 <> Max 5

maxAll :: [Max] -> Max
maxAll = mconcat

--------------------------------------------------------------------------------
-- Estrutura de árvore (usada em 5.7+)
data Arvore a
    = Nula
    | Folha a
    | Raiz a (Arvore a) (Arvore a)
    deriving (Eq, Show)

--------------------------------------------------------------------------------
-- 5.7) mapa na árvore (tipo explícito)
mapa :: (a -> b) -> Arvore a -> Arvore b
mapa _ Nula       = Nula
mapa f (Folha x)  = Folha (f x)
mapa f (Raiz x e d) = Raiz (f x) (mapa f e) (mapa f d)

--------------------------------------------------------------------------------
-- 5.8) somar 5 a cada elemento de uma árvore de inteiros
soma5 :: Arvore Int -> Arvore Int
soma5 = mapa (+5)

--------------------------------------------------------------------------------
-- 5.9) Lista ordenada: inserir, remover, tamanho
data ListaOrd a
    = Nulo
    | a :? (ListaOrd a)
    deriving (Eq, Show)

inserir :: Ord a => a -> ListaOrd a -> ListaOrd a
inserir x Nulo = x :? Nulo
inserir x (y :? ys)
    | x <= y     = x :? (y :? ys)
    | otherwise  = y :? inserir x ys

remover :: Eq a => a -> ListaOrd a -> ListaOrd a
remover _ Nulo = Nulo
remover x (y :? ys)
    | x == y    = ys
    | otherwise = y :? remover x ys

tamanho :: ListaOrd a -> Int
tamanho Nulo = 0
tamanho (_ :? ys) = 1 + tamanho ys

--------------------------------------------------------------------------------
-- 5.10) somar todos os elementos de uma árvore numérica
somaArvore :: Num a => Arvore a -> a
somaArvore Nula = 0
somaArvore (Raiz x e d) = x + somaArvore e + somaArvore d

--------------------------------------------------------------------------------
-- 5.11) percursos pré-ordem e pós-ordem + testes de mesa
preOrdem :: Arvore a -> [a]
preOrdem Nula         = []
preOrdem (Folha x)    = [x]
preOrdem (Raiz x e d) = [x] ++ preOrdem e ++ preOrdem d

posOrdem :: Arvore a -> [a]
posOrdem Nula         = []
posOrdem (Folha x)    = [x]
posOrdem (Raiz x e d) = posOrdem e ++ posOrdem d ++ [x]

arvoreExemplo :: Arvore Int
arvoreExemplo =
    Raiz 15
        (Raiz 11
            (Folha 6)
            (Raiz 12 (Folha 10) Nula))
        (Raiz 20
            Nula
            (Raiz 22 (Folha 21) Nula))

--------------------------------------------------------------------------------
-- 5.12) inserir elemento em árvore de busca binária (BST)
inserirBST :: Ord a => a -> Arvore a -> Arvore a
inserirBST x Nula = Folha x
inserirBST x (Folha y)
    | x < y        = Raiz y (Folha x) Nula
    | x > y        = Raiz y Nula (Folha x)
    | otherwise    = Folha y
inserirBST x (Raiz y e d)
    | x < y      = Raiz y (inserirBST x e) d
    | x > y      = Raiz y e (inserirBST x e)
    | otherwise  = Raiz y e d

--------------------------------------------------------------------------------
-- 5.13) inserir todos elementos de uma lista na árvore (usando 5.12)
inserirTodos :: Ord a => [a] -> Arvore a
inserirTodos = foldl (flip inserirBST) Nula

















