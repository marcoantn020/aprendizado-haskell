
quicksort :: Ord a => [a] -> [a]
quicksort [] = []
quicksort (x:xs) = quicksort esqX ++ [x] ++ quicksort dirX
                where
                    esqX = [y | y <- xs, y < x]
                    dirX = [a | a <- xs, a >= x]