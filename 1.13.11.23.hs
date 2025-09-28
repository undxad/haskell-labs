--1
gcd' :: Int -> Int -> Int
gcd' x y = gcdw (abs x) (abs y)
gcdw :: Int -> Int -> Int
gcdw 0 0 = 0
gcdw x 0 = x
gcdw x y = gcdw y (x `mod` y)
--2
isprime :: Int -> Bool
isprime x =
 if x <= 1
  then False
  else isprimew x 2
isprimew :: Int -> Int -> Bool
isprimew x k =
 if k^2 <= x
  then
   if x `mod` k == 0
    then False
    else isprimew x (k + 1)
  else True
--3
maxRoot :: Int -> Int -> Int -> Double
maxRoot a b c = 
 let
  na = fromIntegral a
  nb = fromIntegral b
  nc = fromIntegral c
  discrim = nb^2 - 4*na*nc
 in
  if discrim >= 0
   then max (((-nb) + (sqrt discrim))/(2*na)) (((-nb) - (sqrt discrim))/(2*na))
   else 0/0
--5
powof2 :: Integer -> Int
powof2 0 = -1
powof2 1 = 0
powof2 x =
 if x `mod` 2 == 0
  then poww (x `quot` 2) 1
  else -1
poww :: Integer -> Int -> Int
poww 1 k = k
poww x k =
 if x `mod` 2 == 0
  then poww (x `quot` 2) (k+1)
  else -1