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

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group


main :: IO ()
main = do
  s <- getLine
  let rles = rle s
  let (lastC, cCount) = last $ rles
  let !_ = dbg (lastC, cCount)
  let backS = dropWhile (== lastC) $ reverse s 
  let !_ = dbg backS
  let ans = s ++ backS
  putStrLn ans
