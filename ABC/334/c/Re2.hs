{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

filterEven :: [a] -> [a]
filterEven xs = [x | (i, x) <- zip [0..] xs, even i]

makeAdjacentPairs :: [Integer] -> Int -> [(Integer, Integer)]
makeAdjacentPairs xs pair = take pair $ filterEven $  zip xs (tail xs)

calcDiff :: [Integer] -> Int -> Integer
calcDiff as pair = sum $ map (\(a, b) -> abs $ b - a) (makeAdjacentPairs as pair)

solveEven :: [Integer] -> Integer
solveEven as = calcDiff as pair
    where
      pair = length as `div` 2

solveOdd :: Int -> [Integer] -> Integer
solveOdd k as = minimum candidates
  where
    len = (k - 1) `div` 2
    lsList = map (calcDiff as) [0 .. len]
    rsList = map (calcDiff (reverse as)) [0 .. len]
    ls = listArray (0, len) lsList :: Array Int Integer
    rs = listArray (0, len) rsList :: Array Int Integer
    candidates = [ls ! i + rs ! (len - i) | i <- [0 .. len]]

main :: IO ()
main = do
  [n, k] <- getInts
  as <- getIntegers
  let ans = if even k
              then solveEven as
              else solveOdd k as
  print ans
