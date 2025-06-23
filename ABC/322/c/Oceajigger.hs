{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import qualified Data.IntSet           as IS
import           Data.List
import           Data.Maybe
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
  [n, m] <- getInts
  as <- getInts
  let s = IS.fromList as
  forM_ [1 .. n] $ \i -> do
    let x = fromJust $ IS.lookupGE i s
    print $ x - i
