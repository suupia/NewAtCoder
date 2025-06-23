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
  [mDef, nDef] <- getInts
  [y, m, d] <- getInts
  let d' =  if d + 1 > nDef then 1 else d + 1
      m' = if (m + dAdd) > mDef then 1 else m + dAdd
      dAdd = if d' == 1 then 1 else 0
      y' = y + mAdd
      mAdd = if m' == 1 then 1 else 0
  putStrLn $ unwords $ map show [y', m', d']
