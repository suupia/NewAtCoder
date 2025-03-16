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

shiftMap grid (s, t) = listArray @UArray (bounds grid) [grid ! (loop h i s, loop w j t) | i <- [1 .. h], j <- [1 .. w]]
  where
    ((1, 1), (h, w)) = bounds grid
    loop m a x = if (a + x) `mod` m == 0 then m else (a + x) `mod` m

main :: IO ()
main = do
  [h, w] <- getInts
  aGrid <- getCharGrid ((1, 1), (h, w))
  bGrid <- getCharGrid ((1, 1), (h, w))
  let ans = or [shiftMap aGrid (s, t) == bGrid | s <- [1 .. h], t <- [1 .. w]]
  putStrLn $ if ans then "Yes" else "No"
