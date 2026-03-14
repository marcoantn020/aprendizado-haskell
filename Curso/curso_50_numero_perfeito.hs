obterDivisores :: Int -> [Int]
obterDivisores num = [x | x <- [1 .. num - 1], mod num x == 0]

numeroPerfeito :: Int -> Bool
numeroPerfeito num
                | sum (obterDivisores num) == num = True
                | otherwise = False


obterNumerosPerfeitos :: Int -> [Int]
obterNumerosPerfeitos num = [x | x <- [1 .. num], numeroPerfeito x]