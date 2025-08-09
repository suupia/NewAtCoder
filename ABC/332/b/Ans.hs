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
  let (gLast, mLast) = foldl' f (0, 0) [1 .. k]
        where
          f (gCur, mCur) _
            | gCur == g = (0, mCur)
            | mCur == 0 = (gCur, m)
            | g - gCur < mCur = (gCur + (g - gCur), mCur - (g - gCur))
            | otherwise = (gCur + mCur, 0)

  putStrLn $ show gLast ++ " " ++ show mLast
