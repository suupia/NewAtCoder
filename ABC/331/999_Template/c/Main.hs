{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.IntMap.Strict qualified as IM

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

main :: IO ()
main = do
  [n] <- getInts
  as <- getInts
  let res = reverse $ scanr (\(x, i) acc -> acc + x * i) 0 $ rle $ sort as
  let !_ = dbg res
  let types = map fst $ reverse . rle . sort $ as
  let !_ = dbg types
  let ansMap = IM.fromList $ zip types res 
  let !_ = dbg ansMap

  let ans = map (ansMap IM.!) as
  putStrLn $ unwords $ map show ans

