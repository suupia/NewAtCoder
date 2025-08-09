{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Ord (comparing, Down(..))
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- 貪欲法で最大 C を求める
countMatches :: [Int] -> [Int] -> Int -> Int
countMatches [] _ _ = 0
countMatches _ [] _ = 0
countMatches (a:as) (b:bs) m
  | a + b >= m = 1 + countMatches as bs m
  | otherwise  = countMatches (a:as) bs m  -- b をスキップ

solve :: IO ()
solve = do
  t <- BS.getLine
  let testCases = read (BS.unpack t)
  replicateM_ testCases $ do
    [n, m] <- getInts
    as <- getInts
    bs <- getInts
    let aSorted = sortBy (comparing Down) as
        bSorted = sort bs
        c = countMatches aSorted bSorted m
        ans = sum as + sum bs - m * c
    print ans

main :: IO ()
main = solve
