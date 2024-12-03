{-# LANGUAGE CPP #-}
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char
import qualified Data.List as List
import Data.Maybe
import Debug.Trace (traceShow)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = List.unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


{-- Main --}

main :: IO ()
main = do 
  n <- getInt
  s <- getLine
  let is11 = all (== '1') $ take ((n+1)`div`2 - 1) s
  let isSlash = s !! (n`div`2) == '/'
  let is22 = all (== '2') $ drop ((n+1)`div`2) s
  putStrLn $ if is11 && isSlash && is22 then "Yes" else "No"
