import Data.Map as Map

dict =
    [("python", "Guido Van Rossum")
     ,("C", "Dennis Ritchie")
     ,("Haskell", "Haskell Curry")
    ]

findKey :: Eq k => k -> [(k,v)] -> Maybe v
findKey key [] = Nothing
findKey key ((k,v):xs) = if key == k
                            then Just v
                            else findKey key xs

mapa = Map.fromList dict