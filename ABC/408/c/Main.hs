{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed
import Data.Array.IArray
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
  -- let arr = foldl' (\acc (l, r) -> acc // [(l, acc ! l + 1), (r + 1, acc ! (r + 1) - 1)]) initArr lrs
  ioArr <- foldM (\arr (l, r) -> do
              v <- readArray arr l
              writeArray arr l (v + 1)
              v' <- readArray arr (r + 1)
              writeArray arr (r + 1) (v' - 1)
              return arr) initArr lrs
  arr <- getElems ioArr
  let scaned = scanl (+) 0 arr
  let scaned' = tail . init $ scaned
  let !_ = dbg scaned'
  let ans = minimum scaned'
  print ans
