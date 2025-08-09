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


f :: Int -> Int -> Array Int Integer -> Maybe Int
f n i xs
  | xs!(n-1) <= 2 * xs!i        = Just 1              -- 右端を直接倒せる
  | next == i                   = Nothing             -- これ以上進めない
  | otherwise                   = (+) <$> Just 1 <*> f n next xs
  where
    m = 2 * xs!i
    -- 区間 (i, n-1) から「サイズ ≤ m で最大のもの」を貪欲に選ぶ
    next = foldl' (\best k ->
                     let v = xs!k
                     in if v <= m && v > xs!best then k else best)
                  i [i+1 .. n-2]        -- n-1 はゴール扱いなので除く


solve :: Int -> [Integer] -> Int
solve n xs = 
  let sortedXs = (xs !! 0) : sort (init . tail $ xs) ++ [xs !! (n - 1)]
      s = listArray (0, n-1) sortedXs :: Array Int Integer
      res = f n 0 s
      ans = case res of
        Nothing -> -1
        Just x -> x + 1
  in ans


main :: IO ()
main = do
  [t] <- getInts
  forM_ [1..t] $ \_ -> do
   [n] <- getInts
   xs <- getIntegers
   let ans = solve n xs
   print ans
