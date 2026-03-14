push :: [Int] -> Int -> [Int]
push pilha x = pilha ++ [x]

top :: [Int] -> Int
top [x] = x
top (x:xs) = top xs

pop :: [Int] -> [Int]
pop [] = error "Pilha vazia"
pop (x:xs) | x == top (x:xs) = xs
           | otherwise = x:pop xs

isEmpty :: [Int] -> Bool
isEmpty [] = True
isEmpty _ = False