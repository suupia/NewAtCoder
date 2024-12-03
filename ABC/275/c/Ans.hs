{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import           Control.Monad
import           Control.Exception
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Data.Maybe
import           Debug.Trace (traceShow)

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

main :: IO ()
main = do
    -- Read the grid as a list of 9 strings
    grid <- replicateM 9 getLine
    -- Compute the result
    let result = solve grid
    -- Print the result
    print result

solve :: [String] -> Int
solve grid = sum [ 1
                 | i <- [0..8], j <- [0..8], grid !! i !! j == '#'
                 , k <- [i..8], l <- [j+1..8], grid !! k !! l == '#'
                 , let di = l - j
                 , let dj = k - i
                 , inBounds (i + di) && inBounds (j - dj)
                 , inBounds (k + di) && inBounds (l - dj)
                 , grid !! (i + di) !! (j - dj) == '#'
                 , grid !! (k + di) !! (l - dj) == '#'
                 ]
  where
    inBounds x = x >= 0 && x < 9