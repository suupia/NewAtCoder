{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

{-- Main --}
f :: Int -> [Int] -> [Int] -> Int -> [[Int]]
f n st [] i = if i == n then [i:st] else (i:st) : f n [] [] (i+1)
f n st (r:remain) i = if i == r then f n (i:st) remain (i+1) else (i:st) : f n [] (r:remain) (i+1)  

main :: IO ()
main = do 
  [n, _] <- getInts
  as <- getInts
  let ans = f n [] as 1
  putStrLn $ unwords $ map show . concat $ ans 
