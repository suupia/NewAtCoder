{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.IntMap.Strict qualified as IM
import Data.Array.Unboxed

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
  let xs = zipWith (+) as [1..]
      ys = map (* (-1)) $ zipWith (-) as [1..]
      !_ = dbg ("xs", xs)
      !_ = dbg ("ys", ys)
  let mp = IM.fromList $ assocs (accumArray (+) 0 (0, 10^6) (map (,1) xs) :: UArray Int Int)
  let ans = foldl' (\acc x -> acc + IM.findWithDefault 0 x mp) 0 ys
      !_ = dbg ("ans", ans)
  print ans
