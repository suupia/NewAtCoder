{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import qualified Data.Vector as V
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


test :: IO ()
test = do
  let n = 5
  let info = [(1, (2, 100)), (1, (3, 200)), (2, (3, 50)), (2, (1, 10)), (3, (4, 100)), (3, (5, 200)), (4, (5, 150)), (4, (2, 1))] :: [(Int, (Int , Integer))]
  -- 重み付き隣接リストをaccumArrayで作成する
  let graph1 = accumArray (flip (:)) [] (1, n) info
  let !_ = dbg graph1
  return ()

main :: IO ()
main = do
  test 
  [n] <- getInts
  abxs <- replicateM n getInts

  let !_ = dbg n
  print n
