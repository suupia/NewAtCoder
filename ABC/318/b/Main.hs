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

main :: IO ()
main = do
  [n] <- getInts
  infos <- replicateM n $ do
    [x1, x2, y1, y2] <- getInts
    return (x1, x2, y1, y2)

  let initialGrid = listArray ((0, 0), (100, 100)) (repeat 0) :: UArray (Int, Int) Int
  let grid = foldl' (\acc (x1, x2, y1, y2) -> acc // [((x, y), 1) | x <- [x1 .. x2 - 1], y <- [y1 .. y2 - 1]]) initialGrid infos :: UArray (Int, Int) Int
  let ans = length $ filter (== 1) (elems grid)

  print ans 
