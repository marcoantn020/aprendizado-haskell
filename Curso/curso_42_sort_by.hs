import Data.List as List

tuplas =
        [("Maria", 25)
        ,("Pedro", 19)
        ,("Joao", 20)
        ,("Carol", 23)
        ]

mySort = sort tuplas

compara :: (Ord a, Ord b) => (a, b) -> (a, b) -> Ordering
compara (a1,b1) (a2,b2)
        | b1 > b2 = GT -- greater than
        | b1 == b2 = EQ -- equal
        | otherwise = LT -- less than

mySort' = sortBy compara tuplas