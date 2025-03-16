{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

horizontalPositive :: [(Int, Int)]
horizontalPositive = [(0, 0), (0, 1), (0, 2), (0, 3), (0, 4)]

horizontalNegative :: [(Int, Int)]
horizontalNegative = [(0, 0), (0, -1), (0, -2), (0, -3), (0, -4)]

verticalPositive :: [(Int, Int)]
verticalPositive = [(0, 0), (1, 0), (2, 0), (3, 0), (4, 0)]

verticalNegative :: [(Int, Int)]
verticalNegative = [(0, 0), (-1, 0), (-2, 0), (-3, 0), (-4, 0)]

diagonalRightUp :: [(Int, Int)]
diagonalRightUp = [(0, 0), (1, -1), (2, -2), (3, -3), (4, -4)]

diagonalRightDown :: [(Int, Int)]
diagonalRightDown = [(0, 0), (1, 1), (2, 2), (3, 3), (4, 4)]

diagonalLeftUp :: [(Int, Int)]
diagonalLeftUp = [(0, 0), (-1, -1), (-2, -2), (-3, -3), (-4, -4)]

diagonalLeftDown :: [(Int, Int)]
diagonalLeftDown = [(0, 0), (-1, 1), (-2, 2), (-3, 3), (-4, 4)]

checkSunuke :: UArray (Int, Int) Char -> (Int, Int) -> [(Int, Int)] -> Bool
checkSunuke grid (i, j) direction = and [bounds grid `inRange` (i + x, j + y) && grid ! (i + x, j + y) == c | ((x, y), c) <- zip direction "snuke"]

calcSunukePattern :: UArray (Int, Int) Char -> (Int, Int) -> [(Int, Int)] -> [(Int, Int)]
calcSunukePattern grid (i,j) direction = if checkSunuke grid (i, j) direction then [(i + x, j + y) | (x, y) <- direction] else []

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))
  let ans = head $ filter (not . null) [calcSunukePattern grid (i, j) pattern | i <- [1..h], j <- [1..w], pattern <- [horizontalPositive, horizontalNegative, verticalPositive, verticalNegative, diagonalRightUp, diagonalRightDown, diagonalLeftUp, diagonalLeftDown]]
  mapM_ (putStrLn . (\(i, j) -> show i ++ " " ++ show j)) ans

