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

-- 各スロットについて、d が出現する時刻をすべて列挙
getAppearTimes :: Int -> [Int] -> Int -> [Int]
getAppearTimes d s m = [t + m * k | (t, x) <- zip [0..] s, x == d, k <- [0..2]]

main :: IO ()
main = do
  [m] <- getInts
  s1 <- map digitToInt <$> getLine
  s2 <- map digitToInt <$> getLine
  s3 <- map digitToInt <$> getLine

  let digits = [0..9]
  let results = [ maximum [t1, t2, t3]
                | d <- digits
                , t1 <- getAppearTimes d s1 m
                , t2 <- getAppearTimes d s2 m
                , t3 <- getAppearTimes d s3 m
                , let times = [t1, t2, t3]
                , length (nub times) == 3 -- 3つの時刻がすべて異なるときのみOK
                ]

  print $ if null results then -1 else minimum results
