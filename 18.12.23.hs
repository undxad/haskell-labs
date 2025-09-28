import Data.Functor
import Data.Tuple
--1(увеличение списка на 3)
f1 :: [Maybe Int] -> [Maybe Int]
f1 lst = fmap (+3) <$> lst
f12 :: [Maybe Int] -> [Maybe Int]
f12 lst = map g lst
g :: Maybe Int -> Maybe Int
g Nothing = Nothing
g (Just x) = Just (x + 3)
--2(изменение роста 1 школьника)
growup1 :: (String, Int) -> Int -> (String, Int)
growup1 (n, h) c = (n, h + c)
growup2 :: (Int, String) -> Int -> (Int, String)
growup2 charact c = swap $ growup1 (swap charact) c
growup3 :: (a, Int) -> Int -> (a, Int)
growup3 charact c = fmap (+ c) charact
--3(изменение роста всего класса)
growups :: [(String, Int)] -> Int -> [(String, Int)]
growups lok c = fmap (\k -> growup1 k c) lok
--4(максимальная точка пересечения)
data Point = Point { x :: Double, y :: Double } deriving (Show,Eq,Ord)
data Line = Line { a :: Double, b :: Double, c :: Double } deriving (Show,Eq,Ord)
intersec :: Line -> Line -> Maybe Point
intersec l1 l2 =
 let
  a1 = a l1
  b1 = b l1
  c1 = c l1
  a2 = a l2
  b2 = b l2
  c2 = c l2
  cond = a1*b2 - a2*b1
 in
  if cond == 0 then Nothing
   else Just (Point {x = (b1*c2 - b2*c1)/cond, y = (a2*c1 - a1*c2)/cond})
--main
maxpoi :: [Line] -> Maybe Point
maxpoi lol = 
 let
  allpoints = [intersec l1 l2 | l1 <- lol, l2 <- lol, l1/=l2]
 in
  foldl (\m x -> if x > m then x else m) Nothing allpoints