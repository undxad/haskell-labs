--5(число 0 и 1 в двоичной запси числа)
bits :: Int -> (Int,Int)
bits x
 |x == 0 = (1,0)
 |otherwise = bitsw x (0,0)
bitsw :: Int -> (Int,Int) -> (Int,Int)
bitsw 1 (z,o) = (z,o+1)
bitsw x (z,o)
 |x `mod` 2 == 1 = bitsw (x `quot` 2) (z,o+1)
 |x `mod` 2 == 0 = bitsw (x `quot` 2) (z+1,o)
--2(наибольшая степень простого делителя)
--степень
degofdiv :: Int -> Int -> Int
degofdiv x d = degofdivw x d 0
degofdivw :: Int -> Int -> Int -> Int
degofdivw x d k =
 if x `mod` d == 0
  then degofdivw (x `div` d) d (k + 1)
  else k
--main
primediv :: Int -> (Int,Int)
primediv x = primedivw x 2 1 2
primedivw ::  Int -> Int -> Int -> Int -> (Int,Int)
primedivw x d deg n =
 if x == 1
  then (d,deg)
  else
   let
    degn = degofdiv x n
   in
    if degn > deg
     then primedivw (div x (n ^ degn)) n degn (n + 1)
     else primedivw (div x (n ^ degn)) d deg (n + 1)