{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
import Data.Array

-- elems get_array -> visualizar vetor
-- elems get_array ! 2 -> visualizar valor de uma posicao especifica
--bounds  elems get_array -> checar limits
get_array = array (1,4) [(1,'A'),(2,'B'),(3,'C'),(4,'D')]

-- matrix 2x2
get_array' = array ((1,1),(2,2)) [((1,1), 'A'), ((1,2), 'B'),((2,1), 'C'),((2,2), 'D')]