{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Main --}

isSame :: UArray (Int, Int) Char -> UArray (Int, Int) Char -> (Int, Int) -> Bool
isSame sGrid tGrid (i, j) = and [sGrid ! (i + x - 1, j + y - 1) == tGrid ! (x, y) | x <- [1..m], y <- [1..m]]
  where (_, (m, _)) = bounds tGrid

main :: IO ()
main = do 
  [n, m] <- getInts
  sGrid <- getCharGrid ((1, 1), (n, n))
  tGrid <- getCharGrid ((1, 1), (m, m))
  let ans = head [(i, j) | i <- [1..n - m + 1], j <- [1..n - m + 1], isSame sGrid tGrid (i, j)]
  putStrLn $ unwords $ map show [fst ans, snd ans] 
