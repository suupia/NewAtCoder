{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Set qualified as Set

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
  as <- getInts
  [m] <- getInts
  bs <- getInts
  [l] <- getInts
  cs <- getInts
  [q] <- getInts
  xs <- getInts
  let candidates = Set.fromList $ [a + b + c | a <- as, b <- bs, c <- cs]
  let ans = map (\x -> if Set.member x candidates then "Yes" else "No") xs
  mapM_ putStrLn ans
