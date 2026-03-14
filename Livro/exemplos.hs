class SimNao a where 
  simnao :: a -> Bool

instance SimNao Int where
    simnao x
            | x < 18 = False
            |otherwise = True