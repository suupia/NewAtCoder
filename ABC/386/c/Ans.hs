{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


-- | Count the number of elements in a foldable structure that satisfy a predicate.
countBy :: (Foldable t) => (e -> Bool) -> t e -> Int
countBy predicate = foldr (\a acc -> if predicate a then acc + 1 else acc) 0

{-- Main --}

solve :: String -> String -> Bool
solve s t
  | s == t = True -- Match with 0 operations 
  | n == m && countBy not (zipWith (==) s t) == 1 = True -- Match with replce operation
  | n - m == 1 = l + r >= m -- Match with delete operation
  | m - n == 1 = l + r >= n -- Match with insert operation
  | otherwise = False
  where
    n = length s
    m = length t
    l = length $ takeWhile id $ zipWith (==) s t -- The number of matched characters from the left
    r = length $ takeWhile id $ zipWith (==) (reverse s) (reverse t) -- The number of matched characters from the right

main :: IO ()
main = do
  k <- getInt
  s <- getLine
  t <- getLine
  putStrLn $ if solve s t then "Yes" else "No"

