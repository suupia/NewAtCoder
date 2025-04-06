{-# LANGUAGE CPP #-}
import Control.Monad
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


isSuperior :: [Int] -> [Int] -> Bool
isSuperior infoX infoY = 
  let (px:cx:fxs) = infoX
      (py:cy:fys) = infoY
      c1 = px >= py
      c2 = Set.intersection (Set.fromList fxs) (Set.fromList fys) == Set.fromList fxs
      c3 = px > py || length fys > length fxs
      !_ = dbg (px, py, cx, cy, fxs, fys, "result", c1, c2, c3, "ans", c1 && c2 && c3)
  in c1 && c2 && c3

main :: IO ()
main = do
  [n, m] <- getInts
  infos <- replicateM n getInts
  let pairs = [(infoX, infoY) | infoX <- infos, infoY <- infos, infoX /= infoY]
  let ans = any (uncurry isSuperior) pairs
  putStrLn $ if ans then "Yes" else "No"
