import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [_, a, b] <- getInts
  cs <- getInts
  print . fst . head .filter (\(_, c) -> c == a + b) . zip [1..] $ cs

