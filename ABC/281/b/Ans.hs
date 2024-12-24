{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Bool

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

  let c1 = isUpper $ head s 
      c3 = isUpper $ last s
  let c2 = checkLength && allDigits && firstIsNotZero
        where
          checkLength = length s == 8 
          middle = tail $ init s
          allDigits = all isDigit middle 
          firstIsNotZero = head middle /= '0' 
  let ans = bool "No" "Yes" (c2 && c1 && c3)
  putStrLn ans 
