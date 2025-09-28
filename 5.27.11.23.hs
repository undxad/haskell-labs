import Data.List
import Data.Ord
--5(числа больше медианы)
--main
upperHalf :: (Fractional a, Ord a) => [a] -> [a]
upperHalf lst = 
 let
  median = upperHalfw lst
 in
  filter (> median) lst
--ищем медиану
upperHalfw :: (Fractional a, Ord a) => [a] -> a
upperHalfw lst =
 let 
  size = length lst
  n = if even size then (div size 2) - 1 else (div size 2)
 in
  (sort lst) !! n
--6(самый часто встречающийся символ)
mostFrequent :: String -> (Char,String)
mostFrequent str =
 let
  char = mf str
  remain = filter (/= char) str
 in
  (char, remain)
--самый "популярный символ"
mf :: String -> Char
mf str = head $ maximumBy (comparing length) $ group $ sort str