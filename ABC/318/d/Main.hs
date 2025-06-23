{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed
import Data.Maybe
import Data.Ord

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n] <- getInts
  infos <- forM [1..(n-1)] $ (\i -> do
    ds <- getInts
    return $ replicate i 0 ++ ds)
  let grid = listArray ((1, 1), (n, n)) (concat infos) :: UArray (Int, Int) Int
  let !_ = dbg grid
  let xs = sortOn (Down . snd) $ assocs grid
  let !_ = dbg xs

  let solve :: [Int] -> Int
      solve choosed 
         | length choosed == n || length choosed == n - 1 = 0
         | otherwise =  let next = head [x | x <- xs, (fst . fst $ x) `notElem` choosed, (snd . fst $ x) `notElem` choosed]
                            cost = snd next
                         in cost + solve (choosed ++ [fst . fst $ next, snd . fst $ next])
  let ans = solve []
  print ans 
