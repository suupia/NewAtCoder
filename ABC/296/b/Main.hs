{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

{-- Main --}

main :: IO ()
main = do
  grid <- getCharGrid ((1, 1), (8, 8))
  let (c, r) = head [(i, j) | i <- [1..8], j <- [1..8], grid ! (i, j) == '*']
  let !_ = dbg (c, r)
  let cow = 8 - c + 1 
  let row = chr(ord 'a' + r - 1)
  let !_ = dbg (cow, row)
  let ans = row : show cow 
  putStrLn ans
