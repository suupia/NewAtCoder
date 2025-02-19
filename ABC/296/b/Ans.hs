import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

main :: IO ()
main = do
  let n = 8
  grid <- getCharGrid ((0, 0), (n - 1, n - 1))
  let (c, r) = head [(i, j) | i <- [0 .. n - 1], j <- [0 .. n - 1], grid ! (i, j) == '*']
  let col = 8 - c 
  let row = chr(ord 'a' + r)
  putStrLn $ row : show col 
