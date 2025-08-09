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
filterEven xs = [x | (i, x) <- zip [0 :: Int ..] xs, even i]

makePairDiffPrefixSums :: [Integer] -> [Integer]
makePairDiffPrefixSums xs = scanl' step 0 pairs
  where
    pairs = filterEven $ zip xs (tail xs)
    step acc (a, b) = acc + abs (b - a)

solveEven :: Int -> [Integer] -> Integer
solveEven k as = prefixSums ! pair
  where
    pair = k `div` 2
    ps = makePairDiffPrefixSums as
    prefixSums = listArray (0, length ps - 1) ps :: Array Int Integer


solveOdd :: Int -> [Integer] -> Integer
solveOdd k as = minimum candidates
  where
    len = (k - 1) `div` 2
    ls = listArray (0, len) (makePairDiffPrefixSums as) :: Array Int Integer
    rs = listArray (0, len) (makePairDiffPrefixSums (reverse as)) :: Array Int Integer
    candidates = [ls ! i + rs ! (len - i) | i <- [0 .. len]]

main :: IO ()
main = do
  [n, k] <- getInts
  as <- getIntegers
  let ans = if even k
              then solveEven k as
              else solveOdd k as
  print ans
