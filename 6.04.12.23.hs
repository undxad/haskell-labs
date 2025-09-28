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