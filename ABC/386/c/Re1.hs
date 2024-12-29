{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


{-- Main --}

insertQuery :: BS.ByteString -> Int -> Char -> BS.ByteString
insertQuery xs k c = BS.take k xs <> BS.pack [c]  <> BS.drop k xs

deleteQuery :: BS.ByteString -> Int -> BS.ByteString
deleteQuery xs k = BS.take k xs <> BS.drop (k + 1) xs

replaceQuery :: BS.ByteString -> Int -> Char -> BS.ByteString
replaceQuery xs k c = BS.take k xs <> BS.pack [c] <> BS.drop (k + 1) xs

differentCharNumber :: BS.ByteString -> BS.ByteString -> Int
differentCharNumber xs ys = length $ filter id $ BS.zipWith (/=) xs ys

canSameWithDelet :: String -> String -> Int -> Bool
canSameWithDelet [] [] count = count <= 1
canSameWithDelet [x] [] count = count <= 1
canSameWithDelet [] [y] count = count <= 1
canSameWithDelet (x:xs) (y:ys) count = if x == y 
                                        then canSameWithDelet xs ys count 
                                        else canSameWithDelet xs (y:ys) (count + 1)
canSameWithDelet _ _ _ = False

main :: IO ()
main = do 
  k <- getInt
  s <- BS.getLine
  t <- BS.getLine
  -- let n = BS.length s 
  -- let canSameWithInsert = or [insertQuery s i c == t | i <- [0..n-1], c <- ['a'..'z']]
  --     canSameWithDelete = or [deleteQuery s i == t | i <- [0..n-1]] 
  --     canSameWithReplace = or [replaceQuery s i c == t | i <- [0..n-1], c <- ['a'..'z']]
  let canSameWithInsert = or [s == deleteQuery t i | i <- [0..BS.length t - 1]]
      canSameWithDelete = (BS.length s == BS.length t + 1 && canSameWithDelet (BS.unpack s) (BS.unpack t) 0) || (BS.length s + 1 == BS.length t && canSameWithDelet (BS.unpack t) (BS.unpack s) 0)
      canSameWithReplace = BS.length s == BS.length t && differentCharNumber s t == 1 
  let ans = s == t || canSameWithInsert || canSameWithDelete || canSameWithReplace
  putStrLn $ if ans then "Yes" else "No" 
