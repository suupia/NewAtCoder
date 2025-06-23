{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.IntMap qualified as IM
import Data.Array.IArray (accumArray)
import Data.Array.Unboxed 

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

-- solve :: Int -> Int -> UArray Int (Int, Int) -> Bool
-- solve n x arr
--   | x == 0    = True  -- i=j が可能なため、A_i - A_i = 0で必ずYes
--   | otherwise = go 0 0
--   where 
--     go i j cur
--       | i >= n || j >= n = cur 
--       | otherwise =
--           let diff = arr ! j - arr ! i
--           in case compare diff x of
--                EQ -> True
--                LT -> go i (j+1)  -- 差を大きくしたい (右を進める)
--                GT -> go (i+1) j  -- 差を小さくしたい (左を進める)


-- solve :: Int -> Int -> Array Int (Int, Int) -> UArray Int Int -> Int
-- solve n m arr sArr = go 0 0
--   where 
--     go i cur
--       | i >= n = cur
--       | otherwise =
--           let j = IM.lookupGE (i + m) sArr :: Int
--           in case j of
--                (0) -> cur
--                otherwise ->
--                  max cur (sArr ! j - sArr ! i)  -- 差を大きくしたい (右を進める)

binarySearch :: (Integral a) => (a -> Bool) -> a -> a
binarySearch f n = go 0 n
  where
    go l r
      | l == r = l
      | otherwise =
        let m = (l + r) `div` 2
         in if f m then go l m else go (m + 1) r

solve n m sArr = maximum [sArr ! (j+1) - sArr ! i | i <- [0..n-1], let j = lookupGE (i + m), j < n]
  where
    lookupGE x = binarySearch (\j -> sArr ! j >= x) n


main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts
  let as' = IM.fromList $ rle . sort $ as
      arr = listArray (0, n-1) $ IM.toList as' :: Array Int (Int, Int)
      sArr = listArray (0, n) $ scanl' (+) 0 (map snd (elems arr)) :: UArray Int Int
      ans = solve n m sArr

  let !_ = dbg ("arr", arr)
  let !_ = dbg ("sArr", sArr)
  let !_ = dbg ("half res", [sArr ! (j+1) - sArr ! i | i <- [1..n-1], let j = lookupGE (i + m), j < n])
        where lookupGE x = binarySearch (\j -> sArr ! j >= x) n

  print ans 
