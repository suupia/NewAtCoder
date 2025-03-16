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

{-- Main --}

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

main :: IO ()
main = do
  n <- getInt
  let grid = listArray @UArray ((1, 1), (n, n)) (repeat '.') 
  let ans = foldl' (\accGrid  (i, j) -> 
            let j = n + 1 - i
            in if i > j then accGrid
                        else if odd i then accGrid // [((x, y), '#') | x <- [1..n], y <- [1..n], i <= x && x <= j && i <= y && y <= j]
                                      else accGrid // [((x, y), '.') | x <- [1..n], y <- [1..n], i <= x && x <= j && i <= y && y <= j]
        ) grid [(i, j) | i <- [1..n], j <- [1..n]]
  let !_ = dbg ans
  forM_ [1..n] $ \i -> do
    putStrLn $ map (\j -> ans ! (i, j)) [1..n]

 
