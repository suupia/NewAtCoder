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

{-- Main --}

main :: IO ()
main = do
  s <- getLine
  -- let result = foldl (\acc c -> "sdf" ++ acc) [] s
  let result = foldl (\acc c -> 
           let lastAdd = if null acc then ' ' else head acc
               isMatch c 
                     | lastAdd == '(' && c == ')' = True
                     | lastAdd == '[' && c == ']' = True
                     | lastAdd == '<' && c == '>' = True
                     | otherwise = False
            in if isMatch c then tail acc else c:acc 
           ) [] s
  let ans = length result == 0
  putStrLn $ if ans then "Yes" else "No"
