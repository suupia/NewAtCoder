{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts
  bs <- getInts
  let f as (b:bs) = if b `elem` as then f (delete b as) bs else f as bs
      f [] bs = bs
      f as [] = as
  let !_ = dbg $ f as bs
  putStrLn $ unwords $ map show $ f as bs
