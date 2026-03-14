{-# OPTIONS_GHC -Wno-overlapping-patterns #-}
--guards
guarda :: Int -> Int
guarda x | x == 0 = 0
         | x == 1 = 1
         | otherwise = 10


--Variavel anonima
an :: Bool -> Bool -> Bool
an False _ = False
an _ False = False
an True True = True