import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

f :: [Int] -> Bool
f [] = True
f [_] = True
f (x:y:xs) = x < y && f (y : xs)

main :: IO ()
main = do
  [n] <- getInts
  as <- getInts
  putStrLn $ if f as then "Yes" else "No"
