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

paintGrid :: Int -> Int -> UArray (Int, Int) Char -> IO (UArray (Int, Int) Char)
paintGrid i j grid = do
  let (h, w) = snd $ bounds grid
  let grid' = grid // [((i, j), '#')]
  return grid'

rotateGrid :: UArray (Int, Int) Char -> UArray (Int, Int) Char
rotateGrid grid = 
  let (h, w) = snd $ bounds grid
  in listArray ((1,1), (w,h))  [grid ! (h - j + 1, i) | i <- [1..h], j <- [1..w]] :: UArray (Int, Int) Char

main :: IO ()
main = do
  [n] <- getInts
  sGrid <- getCharGrid ((1, 1), (n, n))
  tGrid <- getCharGrid ((1, 1), (n, n))

  let sGrids = zip [sGrid , rotateGrid sGrid, rotateGrid . rotateGrid $ sGrid, rotateGrid . rotateGrid . rotateGrid $ sGrid] [0::Int ..]
  let paintActions = [paintGrid i j |  i <- [1..n], j <- [1..n], sGrid ! (i, j) /= tGrid ! (i, j)]

--   let solve tGrid grid cur =
--          if tGrid == grid 
--          then cur
--          else minimum $ [solve tGrid (paintGrid i j grid) cur | i <- [1..n], j <- [1..n]]
--
  let calcDiff xGrid yGrid = length [() | i <- [1..n], j <- [1..n], xGrid ! (i,j) /= yGrid ! (i,j)] 
  let ans = minimum [calcDiff xGrid tGrid + i | (xGrid, i) <- sGrids]

  print ans 

