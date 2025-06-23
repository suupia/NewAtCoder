{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- 二分探索：条件を満たす最小のインデックスを返す
binarySearch :: Int -> Int -> (Int -> Bool) -> Int
binarySearch low high p
  | low >= high = high
  | p mid       = binarySearch low mid p
  | otherwise   = binarySearch (mid + 1) high p
  where mid = (low + high) `div` 2

shift :: BS.ByteString -> BS.ByteString
shift x = BS.drop 1 x <> BS.take 1 x

rotate :: BS.ByteString -> Int -> Int -> BS.ByteString
rotate x l r = BS.take l x <> shift (BS.drop l (BS.take r x)) <> BS.drop r x

testRotate :: IO ()
testRotate = do
  let x = BS.pack "abcdefgh"
  let l = 2
  let r = 5
  let rotated = rotate x l r
  putStrLn $ "Original: " ++ BS.unpack x
  putStrLn $ "Rotated: " ++ BS.unpack rotated

convert :: BS.ByteString -> UArray Int Int
convert ss = listArray (0, n-1) as
    where 
      n = BS.length ss
      as = map (\c -> ord c - ord 'a') (BS.unpack ss)

safeHead n [] = n
safeHead n xs = head xs 


solve :: BS.ByteString -> BS.ByteString 
solve ss = rotate ss l r
   where
      n = BS.length ss
      xs = convert ss
      -- lRes = binarySearch 0 (n-1) (\i -> xs ! i > xs ! (i + 1))
      -- rRes = binarySearch 0 (n-1) (\i -> l < i && xs ! l < xs ! i)
      lRes = safeHead (n-1) $ [i | i <- [0..n-2], xs ! i > xs ! (i + 1)] :: Int
      rRes = safeHead n $ [i | i <- [l..n-1], l < i && xs ! l < xs ! i] :: Int
      l = lRes
      r = rRes
      !_ = dbg ("l", l, "r", r, "n", n, "xs", xs)

main :: IO ()
main = do
  -- testRotate
  [t] <- getInts
  replicateM_ t $ do
    [n] <- getInts
    ss <- BS.getLine
    let ans = solve ss
    putStrLn $ BS.unpack ans
