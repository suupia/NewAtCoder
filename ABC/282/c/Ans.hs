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

delimiter :: String -> Int -> String
delimiter [] _ = []
delimiter (s:ss) cnt = 
   let cnt' = if s == '"' then cnt + 1 else cnt 
       s' = if even cnt && (s == ',') then '.' else s
   in s' : delimiter ss cnt'


main :: IO ()
main = do 
  n <- getInt
  s <- getLine
  let ans = delimiter s 0
  putStrLn ans
