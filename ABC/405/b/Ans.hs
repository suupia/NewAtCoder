import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts
  let condition = (== m) . length . group . sort
      solve xs cur = if condition xs then solve (init xs) (cur + 1) else cur
      ans = solve as 0 :: Int
  print ans
