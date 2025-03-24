import qualified Data.ByteString.Char8 as BS
import Data.Char
import Data.List

readInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n]<-readInts
  putStrLn $ solve n

solve n
 | b== 0 = tail c ++"==" ++ tail c
 | otherwise = c++"=" ++ c
 where
    (a,b)=divMod n 2
    c = replicate a '-' 
