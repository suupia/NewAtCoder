{-# LANGUAGE CPP #-}
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.List (unfoldr)
import Debug.Trace (traceShow)

-- 入力補助
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

solve :: BS.ByteString -> Int
solve s = totalOnes + minDiff
  where
    -- C[i] = (# of 0s) - (# of 1s) in s[0..i-1]
    cList = scanl (\acc ch -> acc + if ch == '0' then 1 else -1) 0 (BS.unpack s)
    totalOnes = BS.count '1' s
    -- C[r-1] - max(C[l-1]) を最小化する → C[i] - maxSoFar
    (minDiff, _) = foldl step (0, 0) cList
    step (res, maxSoFar) ci = (min res (ci - maxSoFar), max maxSoFar ci)

main :: IO ()
main = do
  [t] <- getInts
  replicateM_ t $ do
    [n] <- getInts
    s <- BS.getLine
    print (solve s)

