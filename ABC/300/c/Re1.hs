{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Data.Array.Unboxed (UArray, listArray, (!), bounds)
import Data.IntMap.Strict qualified as IM

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray b $ BS.unpack $ BS.concat xs)

calcCrossSize :: UArray (Int, Int) Char -> (Int, Int) -> Int
calcCrossSize grid (i, j) = length $ takeWhile valid [1..]
  where
    ((1, 1), (h, w)) = bounds grid
    valid d = all (\(di, dj) -> inBounds (i+di, j+dj) && grid ! (i+di, j+dj) == '#')
              [(d, d), (d, -d), (-d, d), (-d, -d)]
    inBounds (x, y) = 1 <= x && x <= h && 1 <= y && y <= w

isCrossCenter :: UArray (Int, Int) Char -> Int -> Int -> Bool
isCrossCenter grid i j =
  grid ! (i, j) == '#' && all adjacentCheck [-1, 1]
  where
    adjacentCheck d = all (\(di, dj) -> inBounds (i+di, j+dj) && grid ! (i+di, j+dj) == '#')
                      [(d, d), (d, -d), (-d, d), (-d, -d)]
    inBounds (x, y) = let ((1,1), (h,w)) = bounds grid in 1 <= x && x <= h && 1 <= y && y <= w

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))
  let n = min h w
  let crossCenters = [(i, j) | i <- [1..h], j <- [1..w], isCrossCenter grid i j]
  let sizes = map (calcCrossSize grid) crossCenters
  let counts = IM.fromListWith (+) [(s, 1) | s <- sizes]
  putStrLn $ unwords [show (IM.findWithDefault 0 k counts) | k <- [1..n]]
