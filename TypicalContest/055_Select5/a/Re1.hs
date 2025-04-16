import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

combinations :: Int -> [a] -> [[a]]
combinations 0 _ = [[]]
combinations _ [] = []
combinations k (x:xs) = map (x:) (combinations (k - 1) xs) ++ combinations k xs

isValid :: Int -> Int -> [Int] -> Bool
isValid p q = (== q) . foldl' (\acc x -> acc * x `mod` p) 1

main :: IO ()
main = do
  [n, p, q] <- getInts
  as <- map (`mod` p) <$> getInts
  let tuples = combinations 5 as
  let ans = length $ filter (isValid p q) tuples
  print ans
