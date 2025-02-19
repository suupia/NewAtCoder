import Data.Maybe (fromMaybe)
import System.IO

inf :: Integer
inf = 2 * 10^18

solve :: Integer -> Integer -> Integer
solve n m
  -- n*n < m の場合は、そもそも最大積 n*n でも M を超えられないので -1
  | n * n < m = -1
  | otherwise =
      let limit = floor (sqrt (fromIntegral m :: Double))
          go i ans
            | i > min limit n = ans
            | otherwise =
                let b = (m + i - 1) `div` i  -- = ceil(m / i)
                in if b <= n
                   then go (i + 1) (min ans (i * b))
                   else go (i + 1) ans

          candidate = go 1 inf
      in if candidate == inf then -1 else candidate

solve

main :: IO ()
main = do
  [n,m] <- map read . words <$> getLine
  print $ solve n m

