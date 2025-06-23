import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

safeIntToDigit :: Int -> Char
safeIntToDigit x = if x >= 0 && x <= 9 then chr (x + ord '0') else '-'

main :: IO ()
main = do
  [n] <- getInts
  let divisors = [j | j <- [1..n], n `mod` j == 0]
      result = [ if null candidates then '-' else safeIntToDigit (minimum candidates)
               | i <- [0..n]
               , let candidates = [j | j <- divisors, i `mod` (n `div` j) == 0]
               ]
  putStrLn result
