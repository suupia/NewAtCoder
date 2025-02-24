{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.List.Extra (groupOn)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

rleOn :: Eq b => (a -> b) -> [a] -> [(a, Int)]
rleOn f = map (\g -> (head g, length g)) . groupOn f

rleBS :: BS.ByteString -> [(Char, Int)]
rleBS = map (\x -> (BS.head x, BS.length x)) . BS.group

{-- Main --}

solve :: [(Char, Int)] -> [(Char, Int)]
solve [] = [] 
solve [(c, i)] = [(c, i)]
solve ((c, i):(d, j):xs) = if c == 'W' && d == 'A' then ('A', 1) : ('C', i) : ('A', j - 1) : solve xs else (c, i) : solve ((d, j):xs)
 
main :: IO ()
main = do
  s <- getLine
  let s' = rle s
  let !_ = dbg s'
  let ans = solve s'
  let decoded = concatMap (\(c, i) -> replicate i c) ans 
  putStrLn decoded 
