import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

-- combinations :: Int -> [a] -> [[a]]
-- combinations _ [] = []
-- combinations n as@(_ : xs)
--   | n == 0 = [[]]
--   | n == 1 = map pure as
--   | n == l = pure as
--   | n > l = []
--   | otherwise = run (l - 1) (n - 1) as $ combinations (n - 1) xs
--   where
--     l = length as

--     run :: Int -> Int -> [a] -> [[a]] -> [[a]]
--     run m k ys cs
--       | m == k = map (ys ++) cs
--       | otherwise = case take (m - k + 1) ys of
--           (q : qs) -> do
--             let dc = product [(m - k + 1) .. (m - 1)] `div` product [1 .. (k - 1)]
--             map (q :) cs ++ run (m - 1) k qs (drop dc cs)
--           [] -> error "Invalid Case"

combinations :: Int -> [a] -> [[a]]
combinations 0 _ = [[]]
combinations _ [] = []
combinations k (x:xs) = map (x:) (combinations (k - 1) xs) ++ combinations k xs

isValid :: Int -> Int -> [Int] -> Bool
isValid p q xs = foldr ((\ x acc -> x * acc `mod` p) . (`mod` p)) 1 xs == q

main :: IO ()
main = do
  [n, p, q] <- getInts
  as <- getInts
  let tuples = combinations 5 as
  let ans = length $ filter (isValid p q) tuples
  print ans
