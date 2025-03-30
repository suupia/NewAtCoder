import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [h, w] <- getInts
  print $ case (h, w) of
    (1, _) -> w
    (_, 1) -> h
    _      -> ((h + 1) `div` 2) * ((w + 1) `div` 2)
