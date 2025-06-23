{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IO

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
  lrs <- replicateM m $ do
    [l, r] <- getInts
    return (l, r)
  initArr <- newListArray (1, n+1) (repeat 0) :: IO (IOUArray Int Int)
  ioArr <- foldM (\arr (l, r) -> do
              v <- readArray arr l
              writeArray arr l (v + 1)
              v' <- readArray arr (r + 1)
              writeArray arr (r + 1) (v' - 1)
              return arr) initArr lrs
  arr <- getElems ioArr
  let scaned = scanl (+) 0 arr
  let scaned' = tail . init $ scaned
  let ans = minimum scaned'
  print ans
