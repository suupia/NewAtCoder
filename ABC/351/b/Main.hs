{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

main :: IO ()
main = do
  [n] <- getInts
  aGrid <- getCharGrid ((1, 1), (n, n))
  bGrid <- getCharGrid ((1, 1), (n, n))
  let diffPoss = [(i, j) | i <- [1 .. n], j <- [1 .. n], aGrid ! (i, j) /= bGrid ! (i, j)]
  let ans = head diffPoss
  putStrLn (show (fst ans) ++ " " ++ show (snd ans))
