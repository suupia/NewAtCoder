{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Set qualified as Set 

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

dir :: Char -> (Int, Int)
dir = \case
  'U' -> (0, 1)
  'D' -> (0, -1)
  'L' -> (-1, 0)
  'R' -> (1, 0)

main :: IO ()
main = do
  n <- getInt
  s <- getLine
  let accum = scanl (\(x, y) c -> let (dx, dy) = dir c in (x + dx, y + dy)) (0, 0) s
  let preCount = length accum 
  let postCount = length $ Set.fromList accum 
  let ans = if preCount == postCount then "No" else "Yes"
  putStrLn ans 
