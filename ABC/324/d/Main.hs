{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.IntSet qualified as IS

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n] <- getInts
  s <- getLine
  let maxI = ceiling (sqrt (fromIntegral (10^13))) :: Int
  let !_ = dbg (maxI)
  let squares = IS.fromList $ [i^2 | i <- [0..maxI]]
  -- let !_ = dbg (squares)
  let allPermutations = nub $ sort $ permutations s 
  let ans = length $ filter (\x -> IS.member (read x) squares) allPermutations
  print ans
