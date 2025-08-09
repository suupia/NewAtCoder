{-# LANGUAGE CPP #-}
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

-- | Given a prefix sums array s and a value m, find the largest i such that s!i <= m.
boundLT :: Int -> Int -> Int -> UArray Int Int -> Int
boundLT m ll rr s = binarySearch (ll, rr)
  where
    binarySearch (l, r)
      | l + 1 == r = if s!r <= m then r else l
      | otherwise =
          let mid = (l + r) `div` 2
          in if s!mid <= m
             then binarySearch (mid, r)
             else binarySearch (l, mid)

test :: IO ()
test = do
  let n = 7
  let xs = [1, 2, 6, 9, 3, 4, 10] :: [Int]
  let sortedXs = (xs !! 0) : sort (init . tail $ xs) ++ [xs !! (n - 1)]
  let s = listArray (0, n-1) sortedXs :: UArray Int Int
  let f m xs = if i == n - 1 then 0 else 1 + f (xs!i) xs
       where i = boundLT (2*m) 0 (n-1) xs
  let ans = f (s!0) s
  -- print ans
  print $ boundLT (2 * s!0) 0 (n-1) s -- should return 0
  let i1 = boundLT (2 * s!0) 0 (n-1) s
  print $ boundLT (2 * s!i1) (0) (n-1) s
  print $ (2 * s!i1, i1+1, n-1)
  putStrLn $ "test"
  print $ boundLT 3 0 (n-1) s -- should return 1
  print $ boundLT 6 0 (n-1) s -- should return 2 
  print $ boundLT 7 0 (n-1) s -- should return 2 
  print $ boundLT 0 0 (n-1) s -- should return 0 
  print $ boundLT 11 0 (n-1) s


-- solve n xs = do
--   let sortedXs = (xs !! 0) : sort (init . tail $ xs) ++ [xs !! (n - 1)]
--   let sArr = listArray (0, n-1) sortedXs :: UArray Int Int
--   let 


main :: IO ()
main = do
  test
  [t] <- getInts
  return ()
