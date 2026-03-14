ehPar :: Int -> Bool
ehPar n = if mod n 2 == 0 then True else False

take_while :: [Int] -> [Int]
take_while lista = takeWhile ehPar lista

drop_while :: [Int] -> [Int]
drop_while lista = dropWhile ehPar lista