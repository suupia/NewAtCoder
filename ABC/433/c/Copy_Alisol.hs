import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char
import Data.List
readInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine
main = do
  s<-getLine
  let (a:b) = group s :: [[Char]]
  print $ sum $ f b a

f [] _ = []
f (b0:b) a
 | b2-a2 /= 1 = f b b0
 | otherwise = min a1 b1 : f b b0
 where
  a1 = length a
  b1 = length b0
  a2 = digitToInt $ head a
  b2 = digitToInt $ head b0
