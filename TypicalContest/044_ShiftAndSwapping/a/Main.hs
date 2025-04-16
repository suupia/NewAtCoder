import           Control.Monad
import           Data.Array.IO
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n, q] <- getInts
  as <- getInts
  qs <- replicateM q getInts
  arr <- newListArray (0, n - 1) as :: IO (IOUArray Int Int)

  foldM_
    ( \shift query -> do
        case query of
          [1, x, y] -> do
            let x' = (x - 1 - shift) `mod` n
                y' = (y - 1 - shift) `mod` n
            a <- readArray arr x'
            b <- readArray arr y'
            writeArray arr x' b
            writeArray arr y' a
            return shift
          [2, _, _] -> do
            let shift' = (shift + 1) `mod` n
            return shift'
          [3, x, _] -> do
            a <- readArray arr ((x - 1 - shift) `mod` n)
            print a
            return shift
          _ -> return shift
    )
    0
    qs
