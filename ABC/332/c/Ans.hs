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
  let resSplit = splitWhen (\(c, _) -> c == '0') res
  let necessaryLogo xs = max b (a + b - m)
                where
                  a = sum [len |('1', len) <- xs]
                  b = sum [len |('2', len) <- xs]
  let ans = maximum $ map necessaryLogo resSplit

  print ans
