{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

rotate :: UArray (Int, Int) Char -> UArray (Int, Int) Char
rotate grid = 
  let ((s, _), (h, _)) = bounds grid
      newGrid = listArray ((s, s), (h, h)) [grid ! (j, i) | i <- [s..h], j <- [s..h]]
  in newGrid

rotete n grid = last . take (n + 1) $ iterate rotate grid


isInArea :: UArray (Int, Int) Char -> Bool
isInArea grid = and [ 0 <= i && i <= 3 && 0 <= j && j <= 3 | ((i, j), _) <- assocs grid , grid ! (i, j) == '#']

isFill p1 p2 p3 = 
  let initGrid = listArray ((0, 0), (3, 3)) (replicate 16 '0') :: UArray (Int, Int) Char
      grid1 = foldl (\g (i, j) -> g // [((i, j), '1')]) initGrid [(i, j) | ((i, j), c) <- assocs p1, c == '#']
      grid2 = foldl (\g (i, j) -> g // [((i, j), '1')]) grid1 [(i, j) | ((i, j), c) <- assocs p2, c == '#']
      grid3 = foldl (\g (i, j) -> g // [((i, j), '1')]) grid2 [(i, j) | ((i, j), c) <- assocs p3, c == '#']
  in sum [1 | ((i, j), c) <- assocs grid3, c == '1'] == 16 

translate grid x y = 
  let ((s, _), (h, _)) = bounds grid
      newGrid = listArray ((s + x, s + y), (h + x, h + y)) [grid ! (i, j) | i <- [s..h], j <- [s..h]]
  in newGrid

-- canFill :: UArray (Int, Int) Char -> UArray (Int, Int) Char -> UArray (Int, Int) Char -> Bool
-- canFill p1 p2 p3 = or [    | x <- [-3..3], y <- [-3..3], z <- [-3..3], let p1' = p1 // [((i, j), '0') | i <- [0..3], j <- [0..3], p1 ! (i, j) == '#'], 
--   let p2' = p2 // [((i, j), '0') | i <- [0..3], j <- [0..3], p2 ! (i, j) == '#'], 
--   let p3' = p3 // [((i, j), '0') | i <- [0..3], j <- [0..3], p3 ! (i, j) == '#'], 
--   isInArea p1' && isInArea p2' && isInArea p3' && isFill p1' p2' p3']

  

main :: IO ()
main = do
  p1 <- getCharGrid ((0, 0), (3, 3))
  p2 <- getCharGrid ((0, 0), (3, 3))
  p3 <- getCharGrid ((0, 0), (3, 3))
  let !_ = dbg p1
  let !_ = dbg p2
  let !_ = dbg p3
  let ans = or [canFill q1 q2 q3 | q1 <- [p1, rotate p1, rotate (rotate p1), rotate (rotate (rotate p1))], 
                                             q2 <- [p2, rotate p2, rotate (rotate p2), rotate (rotate (rotate p2))], 
                                             q3 <- [p3, rotate p3, rotate (rotate p3), rotate (rotate (rotate p3))]]
  return ()
