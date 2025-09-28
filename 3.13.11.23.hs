--5(тейлор для синуса)
--формула привидения :)
norm :: Double -> Double
norm x = if (abs x) < 2*pi
  then x
  else x - 2*pi*(fromInteger(round (x / (2*pi))))
--main
mySin :: Double -> Double -> Double
mySin x eps = mySinw (norm x) (norm x) 1 0 eps
mySinw :: Double -> Double -> Double -> Double -> Double -> Double
mySinw x a n s eps
 | (abs a) <= eps = s
 | otherwise = mySinw x ((-a)*x*x/((n+1)*(n+2))) (n+2) (s+a) eps