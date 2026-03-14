--josephus problem
--f (n,k) onde "n" é o numero de pessoas e o "k" é o salto
--f (1,k) = 1
--f (n,k) = (f (n - 1, k) + k - 1) % n +1

josephus :: Int -> Int -> Int
josephus 1 _ = 1
josephus n k = mod (josephus (n-1) k + k - 1 ) n + 1