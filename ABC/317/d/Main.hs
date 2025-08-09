{-# LANGUAGE CPP #-}
import Control.Monad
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
  [n] <- getInts
  xyz <- replicateM n $ do
    [x, y, z] <- getInts
    return (x, y, z)
  let initT = sum . map (\(_, _, z) -> z) . filter (\(x, y, z) -> x > y) $ xyz
      initA = sum . map (\(_, _, z) -> z) . filter (\(x, y, z) -> x < y) $ xyz
      !_ = dbg ("initT", initT, "initA", initA)
  let !_ = dbg n
  print n
