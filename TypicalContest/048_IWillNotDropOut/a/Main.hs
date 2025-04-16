import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Data.Ord

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main =
  getInts >>= \[n, k] ->
    replicateM n (getInts >>= \[a, b] -> return [a - b, b])
      >>= print . sum . take k . sortOn Down . concat
