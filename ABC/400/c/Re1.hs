{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.IntSet qualified as IS

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

binarySearch :: (Integral a) => (a -> Bool) -> a -> a
binarySearch f n = go 0 n
  where
    go l r
      | l == r = l
      | otherwise =
        let m = (l + r) `div` 2
         in if f m then go l m else go (m + 1) r

-- main :: IO ()
-- main = do
--   [n] <- getInts
--   let as = [1 .. 60]
--   let squares n = filter (\x -> x * x <= n) [1 .. n]
--       bs = concat [squares y | a <- as, let y = n `div` (2^a)] 
--       !_ = dbg bs
--       ans =  IS.size . IS.fromList $  concat [map (\y -> 2 ^ a * y) (squares y) | a <- as, let y = n `div` (2^a)] 
--   let !_ = dbg [squares y | a <- as, let y = n `div` (2^a)]
--   print ans

divCeil :: Integer -> Integer -> Integer
divCeil a b = (a + b - 1) `div` b

test :: IO ()
test = do
  let n = 10
  let test1 = binarySearch (\x -> x * x > 5) n
  let !_ = dbg test1
  pure ()

main :: IO ()
main = do
  test
  [n] <- getIntegers
  let as = [1 .. 60]
  let maxSquares = [(binarySearch (\x -> x * x > (n `div` (2^a))) n ) - 1 | a <- as]
  let !_ = dbg maxSquares
  let ans = sum . map (`divCeil` 2) $ maxSquares
  print ans 
