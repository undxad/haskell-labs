import Data.List
--4(минимальный угол)
--компаратор
decComp :: (Double, Double) -> (Double, Double) -> Ordering
decComp (x1, y1) (x2, y2)
 | corner1 < corner2 = GT
 | corner1 > corner2 = LT
 | otherwise = compare (lov (x1,y1)) (lov (x2,y2))
  where
   corner1 = cor2p (atan2 y1 x1)
   corner2 = cor2p (atan2 y2 x2)
--длина вектора
lov :: (Double, Double) -> Double
lov (x,y) = x * x + y * y
--приводим угол в нужное состояние ([-pi;pi] -> [0;2pi])
cor2p :: Double -> Double
cor2p a = if a < 0 then a + 2 * pi else a
--main
minAngle :: [(Double, Double)] -> (Double, Double)
minAngle = maximumBy decComp