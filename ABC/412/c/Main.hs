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

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- | Given a prefix sums array s and a value m, find the largest i such that s!i <= m.
boundLT :: Integer -> Array Int Integer -> Int
boundLT m s = binarySearch (bounds s)
  where
    binarySearch (l, r)
      | l + 1 == r = if s!r <= m then r else l
      | otherwise =
          let mid = (l + r) `div` 2
          in if s!mid <= m
             then binarySearch (mid, r)
             else binarySearch (l, mid)


f :: Int -> Int -> Array Int Integer -> Maybe Int
f n i xs
  | j == i = Nothing 
  | j == n - 1 = Just 1
  | otherwise = (+) <$> Just 1 <*> f n j xs
  where 
      j = boundLT (2 * xs!i) xs
       -- !_ = dbg ("j", j, "i", i, "xs!i", xs!i) 


solve :: Int -> [Integer] -> Int
solve n xs = 
  let sortedXs = (xs !! 0) : sort (init . tail $ xs) ++ [xs !! (n - 1)]
      s = listArray (0, n-1) sortedXs :: Array Int Integer
      res = f n 0 s
      ans = case res of
        Nothing -> -1
        Just x -> x + 1
      direct = if 2 * s!0 >= s!(n-1) then 2 else 3 * 10^9 
  in min direct ans


main :: IO ()
main = do
  [t] <- getInts
  forM_ [1..t] $ \_ -> do
   [n] <- getInts
   xs <- getIntegers
   let ans = solve n xs
   print ans
