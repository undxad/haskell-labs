--4(корень функции через деление пополам)
root :: (Double -> Double) -> Double -> Double -> Double -> Double
root f a b eps =
 let
  median = (a + b) / 2
 in
  if abs (a - b) <= eps
   then median
   else if f a * f median <= 0
    then root f a median eps
    else root f median b eps
--5(тейлор для синуса)
--формула привидения :)
norm :: Double -> Double
norm x = if (abs x) < 2*pi
  then x
  else
   if x < 0
    then norm (x + 2*pi*(fromInteger(round (x / (2*pi)))))
    else norm (x - 2*pi*(fromInteger(round (x / (2*pi)))))
--main
mySin :: Double -> Double -> Double
mySin x eps = mySinw (norm x) (norm x) 1 0 eps
mySinw :: Double -> Double -> Double -> Double -> Double -> Double
mySinw x a n s eps
 | (abs a) <= eps = s
 | otherwise = mySinw x ((-a)*x*x/((n+1)*(n+2))) (n+2) (s+a) eps