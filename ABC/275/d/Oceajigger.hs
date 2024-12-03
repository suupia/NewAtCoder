{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import           Control.Monad
import           Control.Exception
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Data.Maybe
import           Debug.Trace (traceShow)

import Control.Monad.State
import qualified Data.IntMap as IM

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

f :: Int -> State (IM.IntMap Int) Int
f 0 = return 1
f k = do
  memo <- gets (IM.lookup k)
  case memo of
    Just x -> return x
    Nothing -> do
      i <- f (k `div` 2)
      j <- f (k `div` 3)
      modify (IM.insert k (i + j))
      return (i + j)

main :: IO ()
main = do
  n <- getInt
  let (x, _) = runState (f n) IM.empty
  print x