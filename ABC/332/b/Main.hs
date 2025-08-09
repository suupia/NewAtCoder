{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [k, g, m] <- getInts
  let (gLast, mLast) = foldl
          ( \(gCurr, mCurr) i -> 
             if gCurr == g then
               (0, mCurr)
             else if mCurr == 0 then
               (gCurr, m)
             else
               if (g - gCurr) < mCurr
               then 
                 (gCurr + (g - gCurr), mCurr - (g - gCurr))
               else
                 (gCurr + mCurr, 0)
          )
          (0, 0)
          [1 .. k]
  putStrLn $ show gLast ++ " " ++ show mLast 
