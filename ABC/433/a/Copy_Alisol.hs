import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List

readInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main = do
  [x, y, z] <- readInts
  putStrLn $ f x y z

f x y z
  | not $ null a = "Yes"
  | otherwise = "No"
  where
    a = [1 | v <- [0 .. 1000], (x + v) == (y + v) * z]
