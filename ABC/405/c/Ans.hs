import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Array.IArray

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getArray :: (IArray a e) => (BS.ByteString -> Maybe (e, BS.ByteString)) -> IO (a Int e)
getArray reader  = do
  bs <- BS.getLine
  let parsed = unfoldr reader bs
  let n = length parsed
  return $ listArray (0, n -1) parsed

getIntArray :: (IArray a Int) =>  IO (a Int Int)
getIntArray = getArray (BS.readInt . BS.dropWhile isSpace)

getIntegerArray :: (IArray a Integer) =>  IO (a Int Integer)
getIntegerArray = getArray (BS.readInteger . BS.dropWhile isSpace)

main :: IO ()
main = do
  [n] <- getInts
  as <- getIntegerArray :: IO (Array Int Integer)
  let ssList = scanl' (+) 0 [as ! i | i <- [0..n-1]]
  let ss = listArray (0, n) ssList :: Array Int Integer
  let ans = sum [as ! i * (ss ! (i +1) - as ! i) | i <- [0..n-1]]
  print ans
