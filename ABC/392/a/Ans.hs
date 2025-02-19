import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  as <- getInts
  let bs = permutations as
  let ans = or [b1 * b2 == b3 | [b1, b2, b3] <- bs] 
  putStrLn $ if ans then "Yes" else "No"
