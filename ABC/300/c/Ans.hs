import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Array.Unboxed (UArray, listArray, (!), bounds)
import Data.IntMap.Strict qualified as IM

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray b $ BS.unpack $ BS.concat xs)

inBounds :: UArray (Int, Int) Char -> (Int, Int) -> Bool
inBounds grid (x, y) = let ((1,1), (h,w)) = bounds grid in 1 <= x && x <= h && 1 <= y && y <= w

validCross :: UArray (Int, Int) Char -> (Int, Int) -> Int -> Bool 
validCross grid (i, j) d = all (\(di, dj) -> inBounds grid (i+di, j+dj) && grid ! (i+di, j+dj) == '#')
                           [(d, d), (d, -d), (-d, d), (-d, -d)]

calcCrossSize :: UArray (Int, Int) Char -> (Int, Int) -> Int
calcCrossSize grid (i, j) = length $ takeWhile (validCross grid (i,j)) [1..]

isCrossCenter :: UArray (Int, Int) Char -> Int -> Int -> Bool
isCrossCenter grid i j = grid ! (i, j) == '#' && validCross grid (i, j) 1 

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))
  let n = min h w
  let crossCenters = [(i, j) | i <- [1..h], j <- [1..w], isCrossCenter grid i j]
  let sizes = map (calcCrossSize grid) crossCenters
  let counts = IM.fromListWith (+) [(s, 1) | s <- sizes]
  putStrLn $ unwords [show (IM.findWithDefault 0 k counts) | k <- [1..n]]
