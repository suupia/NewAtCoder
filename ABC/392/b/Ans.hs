import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts
  let xs = [x |x <- [1..n], x `notElem` as]
  print $ length xs
  putStrLn $ unwords $ map show xs
