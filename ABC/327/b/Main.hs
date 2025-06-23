{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine


#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

headSafe n [] = n
headSafe _ (x:_) = x

main :: IO ()
main = do
  [b] <- getIntegers
  let ans = headSafe (-1 :: Integer) [ a | a <- [1..16] :: [Integer], a^a == b]
  print ans
