{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.Unboxed

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Main --}
binarySearch :: UArray Int Int -> Int -> Int
binarySearch as x = go (-1) (length $ elems as)
  where
    go l r
      | r - l <= 1 = l
      | otherwise = let m = (l + r) `div` 2
                    in if as ! m >= x 
                       then go l m 
                       else go m r

calcNotSatisfyPoint :: UArray Int Int -> Int -> Int -> Int
calcNotSatisfyPoint as b i = if inRange (bounds as) i then abs $ as ! i - b else (maxBound :: Int)

main :: IO ()
main = do
  n <- getInt
  as <- sort <$> getInts
  q <- getInt
  bs <- replicateM q getInt
  let as' = listArray (0, n-1) as :: UArray Int Int
  forM_ bs $ \b -> do
    let i = binarySearch (listArray (0, n-1) as) b
    print $ minimum [calcNotSatisfyPoint as' b (i+j) | j <- [-1, 0, 1]]
