{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.Unboxed
import Data.Array.IArray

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

update :: UArray (Int, Int) Bool -> [Int] -> UArray (Int, Int) Bool
update acc as = acc // [((a, b), True) | (a, b) <- zip as (tail as)]

sortPair :: (Int, Int) -> (Int, Int)
sortPair (a, b) = if a < b then (a, b) else (b, a)

main :: IO ()
main = do
  [n, m] <- getInts
  ass <- replicateM m getInts
  let initGoodPairLists = listArray ((1, 1), (n, n)) (repeat False) :: UArray (Int, Int) Bool
  let goodPairLists = foldr (\as acc -> update acc as ) initGoodPairLists ass 
  let !_ = dbg goodPairLists
  -- let discord = filter (\((i, j), flag) -> flag) $ assocs goodPairLists
  let goodCount = length $ nub $ filter (\((i, j), flag) -> flag) $ map (\((i, j), flag) -> (sortPair (i, j), flag)) $ assocs goodPairLists
  let allCount = n * (n-1) `div` 2 
  let ans = allCount - goodCount
  print ans

