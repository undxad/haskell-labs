--2(рекурентная последовательность)
--сумма цифр
s :: Integer -> Integer
s n = foldl (+) 0 (chvsp n)
--число в список
chvsp :: Integer -> [Integer]
chvsp = map (`mod` 10) . takeWhile (> 0) . iterate (`div` 10)
--main
recSum :: Integer -> Integer -> [Integer]
recSum t1 n = map snd $ take (fromIntegral n) $
 iterate (\(k,tk) -> (k+1,tk+s(tk + k))) (1, t1)
--3(коэффициенты бинома Ньютона)
newton :: Int -> [Integer]
newton n = map snd $ take (n+1) $
 iterate (\ (k,ck) ->
  (k+1, ck * (fromIntegral (n - k)) `div` (fromIntegral(k + 1)))) (0,1) 
--6(все натуральные числа до n)
allDigits :: Integer -> [Integer]
allDigits n = concatMap digits [1..n]
--число в список, но в правильном порядке
digits :: Integer -> [Integer]
digits = map (`mod` 10) . reverse . takeWhile (> 0) . iterate (`div` 10)
--версия с ручной итерацией
allDigitsH :: Integer -> [Integer]
allDigitsH n = concatMap digitsh [1..n]
--число в список(руками)
digitsh :: Integer -> [Integer]
digitsh n = if n < 10 then [n] else digitshw n [ ]
digitshw :: Integer -> [Integer] -> [Integer]
digitshw n lst = if n > 9 then digitshw (n `div` 10) ((n `mod` 10) : lst) else n : lst