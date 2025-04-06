{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.IntSet qualified as IS

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

binarySearch :: (Int -> Bool) -> Int -> Int
binarySearch f n = go 0 n
  where
    go l r
      | l == r = l - 1
      | otherwise =
        let m = (l + r) `div` 2
         -- in if f m then go l m else go (m + 1) r
            -- !_ = dbg (l, r, m)
         in if f m
              then go (m + 1) r
              else go l m

divCeil :: Int -> Int -> Int
divCeil a b = (a + b - 1) `div` b

test :: IO ()
test = do
  let n = 10
  let test1 = binarySearch (\x -> x * x <= 5) n
  let !_ = dbg (test1 == 2, test1)
  let test2 = binarySearch (\x -> x * x <= 4) n
  let !_ = dbg (test2 == 2, test2)
  let test3 = binarySearch (\x -> x * x <= 3) n
  let !_ = dbg (test3 == 1, test3)
  pure ()

main :: IO ()
main = do
  test
  [n] <- getInts
  let as = [1 .. 60]
  let maxSquares = [binarySearch (\x -> x * x <= (n `div` (2^a))) n | a <- as]
  let !_ = dbg maxSquares
  let maxSquares' = filter (\x -> any (== 0) [mod n (2^a) | a <- as]) maxSquares
  let !_ = dbg maxSquares'
  let ans = sum $ maxSquares'
  print ans 
