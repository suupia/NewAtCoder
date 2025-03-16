import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

solve :: Integer -> Int -> Integer
solve x n 
   | n <= 0 = x
   | otherwise = x - x `mod` 10 ^ n

calcTruncateDigit :: Integer -> Int
calcTruncateDigit x = length (show x) - 1 - 2

main :: IO ()
main = do
  [n] <- getIntegers
  let ans = solve n (calcTruncateDigit n)
  print ans

