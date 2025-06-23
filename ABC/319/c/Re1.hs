{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed
import Data.Array.IArray

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

linesToCheck :: [[Int]]
linesToCheck = [
              [0,1,2], [3,4,5], [6,7,8],
              [0,3,6], [1,4,7], [2,5,8],
              [0,4,8], [2,4,6]
              ]

isDisappointing :: UArray Int Int -> [Int] -> Bool
isDisappointing grid revealOrder = any check linesToCheck
                  where 
                    check [a, b, c] = 
                      let va = grid ! a
                          vb = grid ! b
                          vc = grid ! c
                          oa = revealOrder !! a
                          ob = revealOrder !! b
                          oc = revealOrder !! c
                      in (va == vb && oa < oc && ob < oc) ||
                         (va == vc && oa < ob && oc < ob) ||
                         (vb == vc && ob < oa && oc < oa)

main :: IO ()
main = do
  cells <- concat <$> replicateM 3 getInts
  let params = permutations [0..8]
  let total = length params
  let grid = listArray (0, 8) cells :: UArray Int Int
  let disappoins = length . filter (not . isDisappointing grid) $ params
  let ans = fromIntegral disappoins / fromIntegral total :: Double 
  print ans 
