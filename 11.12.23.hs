{-один из вариантов расстановки кораблей(правильной)
ship1 = Ship [(2,2),(3,2),(4,2)] [True,True,True]
ship2 = Ship [(7,1)] [True]
ship3 = Ship [(10,1),(10,2)] [True,True]
ship4 = Ship [(3,5),(3,6)] [True,True]
ship5 = Ship [(6,4),(6,5),(6,6),(6,7)] [True,True,True,True]
ship6 = Ship [(8,4)] [True]
ship7 = Ship [(10,5)] [True]
ship8 = Ship [(1,9),(2,9)] [True,True]
ship9 = Ship [(4,10)] [True]
ship10 = Ship [(7,9),(8,9),(9,9)] [True,True,True]
[ship1,ship2,ship3,ship4,ship5,ship6,ship7,ship8,ship9,ship10]-}
import Data.List
--клетка поля
data Cell = Pusto | Zanyato | Vistrel
--корабль
data Ship = Ship { position :: [(Int,Int)] , condition :: [Bool] }
 deriving (Show,Eq,Ord)
--описание хода
data Step = Promah | Ranen | Sbit | Takoy_hod_uje_bil
 deriving (Show,Eq,Ord)
--1а(координаты каждой клетки корабля)
getShipCells :: Ship -> [(Int, Int)]
getShipCells x = position x
--на будущее
getShipState :: Ship -> [Bool]
getShipState ship = condition ship
--1б(правильность размещения)
goodPair :: Ship -> Ship -> Bool
goodPair x1 x2 =
 let
  sh1 = position x1
  sh2 = position x2
 in
  not (any (contactsh sh1) sh2)
--касаются ли координаты?
contact :: (Int,Int) -> (Int,Int) -> Bool
contact (x1,y1) (x2,y2) = abs (x1 - x2) <= 1 && abs (y1 - y2) <= 1 &&
 (x1 <= 10) && (x1 >= 1) && (x2 <= 10)&& (x2 >= 1) && {-это нужно для для пункта в)-}
 (y1 <= 10) && (y1 >= 1) && (y2 <= 10)&& (y2 >= 1)
--теперь непосредственно с кораблем
contactsh :: [(Int,Int)] -> (Int,Int) -> Bool
contactsh x cell = any (contact cell) x
--1в(размещение всех кораблей)
goodPosition :: [Ship] -> Bool
goodPosition los = (verify los) && (all (\x -> numberOfSh los x) [1,2,3,4])
--проверка числа кораблей 
numberOfSh :: [Ship] -> Int -> Bool
numberOfSh los n = 
 let
  lst = map position los
 in
  length (filter (\x -> length x == n) lst) == 5 - n
--проверим попарную расстановку
verify :: [Ship] -> Bool
verify los = all (\x -> all (goodPair x) (delete x los)) los
--1г(реализация хода)
doTurn :: [Ship] -> (Int,Int) -> (Step, [Ship])
doTurn los (x,y) = recturn los (x,y)
 where
  recturn s (x,y) =
   if null s then (Promah, los)
    else if (x,y) `elem` (position (head s)) then (chtoeto (head s) (x,y) los)
     else recturn (tail s) (x,y)
--убил? ранил?
chtoeto :: Ship -> (Int, Int) -> [Ship] -> (Step, [Ship])
chtoeto s (x,y) los
 | m == False = (Takoy_hod_uje_bil, los)
 | m == True && (length (filter (\x -> x == False) cond) + 1) ==
  length cond = (Sbit,(newshl s n los))
 | otherwise = (Ranen,(newshl s n los))
  where
   n = head (elemIndices (x,y) (position s)){-есть ли более простой способ узнать индекс?-}
   cond = condition s
   m = cond !! n
--меняем список кораблей
newshl :: Ship -> Int -> [Ship] -> [Ship]
newshl s n los =
 let
  m = head (elemIndices s los)
  cond = condition s
 in
  take m los ++
   [Ship {position = position s,
    condition = (take n cond ++ [False] ++ drop (n + 1) cond)}] ++
	 drop (m + 1) los