
import Control.Monad
main = do
 n <- readLn
 txys <- replicateM n $ map read . words <$> getLine
 putStrLn $ if analyze ([0,0,0]:txys) then "Yes" else "No"

-- 要素が２つになるまで再帰
analyze [a,b] = reachable a b
analyze (a:b:xs) = reachable a b && analyze (b:xs)

reachable [t1,x1,y1] [t2,x2,y2] = 
 (dt >= dx + dy) && ( (dt - dx - dy) `mod` 2 == 0)
 where dx = abs(x2-x1); dy = abs(y2-y1); dt = t2-t1

-- main = do
--  n <- readLn
--  txys <- replicateM n $ map read . words <$> getLine

--  -- print $ sum $ zipWith (*) (cycle [1, -1]) $ reverse $ sort a_s

--  isDSmallThanTime :: n -> x -> y -> Bool
--  isDSmallThanTime n x y = if (calcD )

--  calcD :: (x1 , y1) -> (x2 , y2) -> Integer
--  calcD (x1,y1) (x2,y2) = abs (x1-y1) + abs (y1 - y2)
 
--  sameEvenOrOdd :: a -> b -> Bool
--  sameEvenOrOdd x y = if (x - y ) `mod` 2 == 0
--                      then True
--                      else False



