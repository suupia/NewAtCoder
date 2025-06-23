{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed (UArray)
import Data.Array.IArray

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
  ps <- getInts
  let ps' = listArray (0, n-1) ps :: UArray Int Int
  let ups = [i | i <- [1..n-2], ps' ! (i-1) < ps' ! i, ps' ! i > ps' ! (i+1)]
  let downs = [i | i <- [1..n-2], ps' ! (i-1) > ps' ! i, ps' ! i < ps' ! (i+1)]
  let !_ = dbg ("ups", ups)
  let !_ = dbg ("downs", downs)
  let ups' = 0 : ups ++ [n-1]
  let downs' = 0 : downs ++ [n-1]
  let upList = listArray (0, length ups' - 1) ups' :: UArray Int Int
  let downList = listArray (0, length downs' - 1) downs' :: UArray Int Int
  let !_ = dbg ("upList", upList)
  let !_ = dbg ("downList", downList)
  let b = bounds upList
  let upListLength = snd b - fst b + 1
  let !_ = dbg ("upListLength", upListLength)
  let ans1 = sum [(upList ! i - downList ! i) * (upList ! (i+1) - downList ! (i+1)) | i <- [1.. upListLength - 2]]
  let ans2 = sum [(upList ! i - downList ! (i-1)) * (upList ! (i+1) - downList ! i) | i <- [1.. upListLength - 2]]
  let !_ = dbg ("ans1", ans1)
  let !_ = dbg ("ans2", ans2)
  let ans = if upList ! 1 > downList ! 1 then ans1 else ans2
  print ans 
