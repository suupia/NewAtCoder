{-# LANGUAGE CPP #-}
import Control.Monad.State
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import qualified Data.Map.Strict as M

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

divCeil :: Integer -> Integer -> Integer
divCeil x y = (x + y - 1) `div` y

divFloor :: Integer -> Integer -> Integer
divFloor x y = x `div` y

f :: Integer -> State (M.Map Integer Integer) Integer
f 1 = return 0 
f x = do
  m <- gets (M.lookup x)
  case m of
    Just v -> return v
    Nothing -> do
      i <- f (x `divFloor` 2) 
      j <- f (x `divCeil` 2)
      modify (M.insert x (x + i + j))
      return (x + i + j)


main :: IO ()
main = do
  [n] <- getIntegers
  print $ evalState (f n) M.empty
