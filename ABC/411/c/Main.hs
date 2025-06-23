{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed (UArray)
import Data.Array.IArray
import Data.Array.IO
import Data.Array.MArray

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

readArraySafe :: IOUArray Int Bool -> Int -> Bool -> IO Bool
readArraySafe arr i def = do
  boundsArr <- getBounds arr
  let (l, u) = boundsArr
  if i < l || i > u
    then return def
    else readArray arr i


main :: IO ()
main = do
  [n, q] <- getInts
  as <- getInts
  arr <- newListArray (1, n) (repeat False) :: IO(IOUArray Int Bool)
  foldM_ (\cnt a -> do
    val <- readArray arr a 
    writeArray arr a (not val)
    next <- if val
                then do 
                   left <- readArraySafe arr (a - 1) False
                   right <- readArraySafe arr (a + 1) False
                   case (left, right) of
                     (False, False) -> return (cnt - 1)
                     (True, False) -> return cnt
                     (False, True) -> return cnt
                     (True, True) -> return (cnt + 1) 
                else do
                    left <- readArraySafe arr (a - 1) False
                    right <- readArraySafe arr (a + 1) False
                    case (left, right) of
                      (False, False) -> return (cnt + 1)
                      (True, False) -> return cnt
                      (False, True) -> return cnt
                      (True, True) -> return (cnt - 1)
    print next
    return next
    ) (0 :: Int) as
