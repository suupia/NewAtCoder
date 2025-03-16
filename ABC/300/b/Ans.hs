import           Control.Monad
import           Data.Array.IArray
import           Data.Array.Unboxed    (UArray)
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

shiftMap :: UArray (Int, Int) Char -> (Int, Int) -> UArray (Int, Int) Char
shiftMap grid (s, t) = listArray @UArray (bounds grid) [grid ! ((i + s) `mod` h, (j + t) `mod` w) | i <- [0 .. h-1], j <- [0 .. w-1]]
  where
    ((0, 0), (h', w')) = bounds grid
    h = h' + 1
    w = w' + 1

main :: IO ()
main = do
  [h, w] <- getInts
  aGrid <- getCharGrid ((0, 0), (h - 1, w - 1))
  bGrid <- getCharGrid ((0, 0), (h - 1, w - 1))
  let ans = or [shiftMap aGrid (s, t) == bGrid | s <- [1 .. h], t <- [1 .. w]]
  putStrLn $ if ans then "Yes" else "No"
