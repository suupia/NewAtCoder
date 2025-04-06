{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

mex :: [Int] -> Int
mex xs = head ([0..] \\ xs)

calc :: Int -> UArray Int Int -> UArray Int Int -> Int
calc e mCount xCount = sum [mex [i, e, j] * (mCount ! i) * (xCount ! j) | i <- [0..2], j <- [0..2]]

solve :: [(Char, Int)] -> UArray Int Int -> UArray Int Int -> Int -> Int
solve [] _ _ acc = acc
solve ((c, a):xs) mCount xCount acc
  | c == 'M'  = solve xs (mCount // [(a, mCount ! a + 1)]) xCount acc
  | c == 'E'  = solve xs mCount xCount (acc + calc a mCount xCount)
  | c == 'X'  = solve xs mCount (xCount // [(a, xCount ! a - 1)]) acc
  | otherwise = error "Invalid input"

countXOccurrences :: String -> [Int] -> UArray Int Int
countXOccurrences s as =
  accumArray (+) 0 (0, 2) [(a, 1) | (char, a) <- zip s as, char == 'X']

main :: IO ()
main = do
  [n] <- getInts
  as <- getInts
  s <- getLine
  let xs = zip s as
  let initMCount = listArray (0, 2) [0, 0, 0] :: UArray Int Int
      initXCount = countXOccurrences s as
  let ans = solve xs initMCount initXCount 0
  print ans
