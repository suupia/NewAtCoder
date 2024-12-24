{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Main --}

-- Function to compute the maximum frequency of elements in a list
maxFrequency :: [Int] -> Int
maxFrequency hs
  | null hs   = 0
  | otherwise = maximum $ map length $ group $ sort hs

-- Function to compute the maximum run length of equal elements
maxRunLength :: [Int] -> Int
maxRunLength [] = 0
maxRunLength (x:xs) = go 1 x xs
  where
    go currentMax _ [] = currentMax
    go currentMax prev (y:ys)
      | y == prev  = go (max currentMax (currentCount + 1)) y ys
      | otherwise  = go (max currentMax currentCount) y ys
      where
        currentCount = currentMax `max` 1

main :: IO ()
main = do
    -- Read the number of buildings
    n <- readLn :: IO Int
    -- Read the heights of the buildings
    hs <- fmap (map read . words) getLine :: IO [Int]
    
    -- Create an array for efficient index-based access
    let heightsArray = listArray (0, n-1) hs
    
    -- Compute maximum run length for K = 1
    let maxRun = maximum $ map length $ group hs
    
    -- Generate all possible step sizes K from 2 to N
    let ks = [2..n]
    
    -- For each K, generate all possible starting positions s (0 to K-1)
    let computeMaxForK k =
            let sList = [0..k-1]
                -- For each starting position s, collect the heights at positions s, s+k, s+2k, ...
                groups = [ [ heightsArray ! i | i <- [s, s + k .. n-1] ] | s <- sList ]
                -- For each group, compute the maximum frequency of heights
                maxFreqs = map maxFrequency groups
            in if null maxFreqs then 0 else maximum maxFreqs
    
    -- Compute the maximum frequency across all K >= 2
    let maxFreqK2 = if null ks then 0 else maximum [ computeMaxForK k | k <- ks ]
    
    -- The final answer is the maximum of maxRun and maxFreqK2
    let maxAns = maximum [maxRun, maxFreqK2]
    
    -- Print the result
    print maxAns