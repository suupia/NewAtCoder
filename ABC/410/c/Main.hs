{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array.IArray
import           Data.Array.Unboxed
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)
import          Data.Array.IO
import          Data.Array.IArray

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, q] <- getInts
  qs <- replicateM q getInts
  arr <- newListArray (0, n-1) [1..] :: IO (IOUArray Int Int)
  
  foldM_
    ( \s query -> do
        let f p = (p+s)`mod`n
        case query of
          [1, p, x] -> do
            writeArray arr (f (p-1)) x
            return s 
          [2, p] -> do
            ans <- readArray arr (f (p-1))
            print ans
            return s 
          [3, k] -> do
            return $ f k  
    )
    (0 :: Int)
    qs
