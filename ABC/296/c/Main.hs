{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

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


isInRange x a b = b - a <= x

solve n x as = go 0 0 0
  where
    go l r acc
      | l == n - 1 = acc
      | otherwise =
        let nextR = find (\i -> not (isInRange x l (as ! i))) [r .. n-1]
            newR = fromMaybe maxBound nextR
            count = length [i | i <- [r .. n-1], as ! i - as ! l == x]
            !_ = dbg (l, newR, count)
        in go (l + 1) newR (acc + count)


main :: IO ()
main = do
  [n, x] <- getInts
  as <- sort <$> getInts
  let as' = listArray (0, n - 1) as :: UArray Int Int
  let !_ = dbg $ solve n x as'
  let ans = (> 0) $ solve n x as'
  putStrLn $ if ans then "Yes" else "No"
