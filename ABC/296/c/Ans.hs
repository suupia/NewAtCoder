import qualified Data.Set as Set

solve :: Int -> Int -> [Int] -> Bool
solve n x as = any (\a -> Set.member (a + x) setA) as
  where
    setA = Set.fromList as

main :: IO ()
main = do
  [n, x] <- map read . words <$> getLine
  as <- map read . words <$> getLine
  putStrLn $ if solve n x as then "Yes" else "No"
