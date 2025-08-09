{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

naive :: Integer -> Integer
naive n = 
  let ans =
        fromIntegral $ length
          [ ()
            | a <- [1 .. n],
              b <- [1 .. n],
              a /= b,
              c <- [1 .. n],
              b /= c,
              c /= a,
              a `mod` b == c
          ]
  in ans 

test :: IO ()
test = do 
  let n = 7
  let ans = naive n
  let !_ = dbg ("n", n, "ans", ans)
  let isCorrect = ans == 12
  let !_ = dbg ("isCorrect", isCorrect)
  return ()

main :: IO ()
main = do
  test
  [n] <- getInts
  let !_ = dbg n
  print n
