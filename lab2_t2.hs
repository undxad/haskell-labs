degofdiv :: Int -> Int -> Int
degofdiv x d = degofdivw x d 0
degofdivw :: Int -> Int -> Int -> Int
degofdivw x d k =
 if x `mod` d == 0
  then degofdivw (x `div` d) d (k + 1)
  else k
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