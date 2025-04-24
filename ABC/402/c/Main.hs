{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed 

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

calcLargest :: [Int] -> UArray Int Int -> Int -> Int
calcLargest [] _ cur = cur
calcLargest (a : as) indexList cur = calcLargest as indexList (max cur (indexList ! a))

main :: IO ()
main = do
  [n, m] <- getInts
  infos <- replicateM m getInts
  bs <- getInts
  let bs' = map snd $ sort $ zip bs [0..]
  let !_ = dbg bs'
  let indexList = listArray (0, n-1) bs' :: UArray Int Int
  let !_ = dbg indexList
  let ansList = map (\info -> calcLargest (map (\x -> x - 1) (tail info)) indexList 0) infos
  let !_ = dbg ansList
  let anss = accumArray (+) 0 (0, n-1) $ zip ansList (repeat 1) :: UArray Int Int
  let !_ = dbg anss
  let es = elems anss
  let !_ = dbg es
  let ans = scanl (+) 0 es
  let !_ = dbg ans
  let ans' = tail ans
  mapM_ print ans'
