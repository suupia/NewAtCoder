{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Data.List
import Data.Set qualified as Set
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


isDupe xs = any
  ((\ (_, i) -> i > 1) . (\ x -> (head x, length x)))
  (group $ sort xs)

main :: IO ()
main = do
  [n] <- getInts
  as <- getInts
  let isExist = not . isDupe . filter (/= -1) $ as
  let remain = Set.toList $ Set.difference (Set.fromList [1..n]) (Set.fromList as)
  let !_ = dbg remain
  let convert [] _ = []
      convert xs [] = xs
      convert (x : xs) (r : remain) = if x == -1 then r : convert xs remain else x : convert xs (r : remain)
  let ansAs = convert as remain
  putStrLn $ if isExist then "Yes" else "No"
  when isExist $ putStrLn $ unwords (map show ansAs)

