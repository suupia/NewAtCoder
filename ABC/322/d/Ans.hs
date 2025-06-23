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
      newGrid = listArray ((s, s), (h, h)) [grid ! (h - j, i) | i <- [s..h], j <- [s..h]]
  in newGrid

translate :: UArray (Int, Int) Char -> Int -> Int -> Maybe (UArray (Int, Int) Char)
translate grid dx dy =
  let ((s, _), (h, _)) = bounds grid
      shifted = [((i + dx, j + dy), '#') | i <- [s..h], j <- [s..h], grid ! (i, j) == '#']
      inside = all ((\ (i, j) -> 0 <= i && i <= 3 && 0 <= j && j <= 3) . fst) shifted
  in if inside then Just (accumArray (\ _ x -> x) '.' ((0, 0), (3, 3)) shifted) else Nothing

merge :: UArray (Int, Int) Char -> UArray (Int, Int) Char -> Maybe (UArray (Int, Int) Char)
merge a b =
  let allCells = [((i, j), '#') | i <- [0..3], j <- [0..3], let ca = a ! (i,j), let cb = b ! (i,j), ca == '#' || cb == '#']
      overlap = any (\(i,j) -> a ! (i,j) == '#' && b ! (i,j) == '#') [(i,j) | i <- [0..3], j <- [0..3]]
  in if overlap then Nothing else Just (accumArray (\ _ x -> x) '.' ((0, 0), (3, 3)) allCells)

isFill :: UArray (Int, Int) Char -> Bool
isFill grid = all (\(i,j) -> grid ! (i,j) == '#') [(i,j) | i <- [0..3], j <- [0..3]]

allRotations :: UArray (Int, Int) Char -> [UArray (Int, Int) Char]
allRotations g = take 4 $ iterate rotate g

canFill :: UArray (Int, Int) Char -> UArray (Int, Int) Char -> UArray (Int, Int) Char -> Bool
canFill p1 p2 p3 = or
  [ isFill c3
  | r1 <- allRotations p1
  , r2 <- allRotations p2
  , r3 <- allRotations p3
  , dx1 <- [-3..3], dy1 <- [-3..3]
  , let Just t1 = translate r1 dx1 dy1
  , dx2 <- [-3..3], dy2 <- [-3..3]
  , Just t2 <- [translate r2 dx2 dy2]
  , Just c2 <- [merge t1 t2]
  , dx3 <- [-3..3], dy3 <- [-3..3]
  , Just t3 <- [translate r3 dx3 dy3]
  , Just c3 <- [merge c2 t3]
  ]

main :: IO ()
main = do
  p1 <- getCharGrid ((0, 0), (3, 3))
  p2 <- getCharGrid ((0, 0), (3, 3))
  p3 <- getCharGrid ((0, 0), (3, 3))
  putStrLn $ if canFill p1 p2 p3 then "Yes" else "No"
