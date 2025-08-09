{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.List.Split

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
  [n, m] <- getInts
  s <- getLine
  let res = rle s
  let !_ = dbg res
  let resSplit = splitWhen (\(c, _) -> c == '0') res
  let !_ = dbg resSplit
  let nesessaryLogo xs = max b (a + b - m)
                where
                  a = sum $ map snd $ filter ((== '1') . fst) xs
                  b = sum $ map snd $ filter ((== '2') . fst) xs
  let logoCount = map nesessaryLogo resSplit
  let !_ = dbg logoCount 
  let ans = maximum logoCount

  print ans
