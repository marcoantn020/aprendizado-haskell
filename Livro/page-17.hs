stringIsPar :: String -> Bool
stringIsPar str = length str `mod` 2 == 0

myReverse :: [String] -> [String]
myReverse [] = []
myReverse (x:xs) = myReverse xs ++ [x]

myLengthString :: [String] -> [Int]
myLengthString [] = []
myLengthString (x:xs)
        | length x `mod` 2 == 0 = myLengthString xs
        | otherwise = length x : myLengthString xs

myHead :: [a] -> a
myHead = last . reverse

isPalindromo :: String -> Bool
isPalindromo str = str == reverse str

myTupla :: Int -> (Int, Int, Int, Int)
myTupla x = (x*2, x*3,x*4,x*5)