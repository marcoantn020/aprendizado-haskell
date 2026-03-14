{-# OPTIONS_GHC -Wno-overlapping-patterns #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
-- Tuplas
func :: (Int,Int) -> (Int, Int) -> (Int, Int)
func (a,b) (c,d) = (a+c, b+d)

-- estrair dados de tuplas
nomes :: (String, String, String)
nomes = ("Marco", "Curso", "Haskell")

select_prim (x,_,_) = x
select_sec (_,y,_) = y
select_th (_,_,z) = z