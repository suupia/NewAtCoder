{-# LANGUAGE CPP #-}
import Control.Monad 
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


same :: BS.ByteString -> BS.ByteString -> Bool
same s t = s == t

-- s == t - 1
sameWithElase :: BS.ByteString -> BS.ByteString -> Bool
sameWithElase s t = or [s == erase i t | i <- [0 .. BS.length t - 1]]

sameWithAdd :: BS.ByteString -> BS.ByteString -> Bool
sameWithAdd s t = or [erase i s == t | i <- [0 .. BS.length s - 1]]

sameWithReplace :: BS.ByteString -> BS.ByteString -> Bool
sameWithReplace s t = or [erase i s == erase i t | i <- [0 .. BS.length s - 1]]

erase :: Int -> BS.ByteString -> BS.ByteString
erase i xs = BS.take i xs <> BS.drop (i + 1) xs


main :: IO ()
main = do
  info <- words <$> getLine 
  let n = read (head info) :: Int 
      t = BS.pack (info !! 1)
  ss <- replicateM n BS.getLine

  let ans = foldl' (\acc (i, s) -> do
              let exist = ((BS.length s == BS.length t) && same s t)
                        ||((BS.length s == BS.length t - 1) && sameWithElase s t)
                        ||((BS.length s - 1 == BS.length t) && sameWithAdd s t)
                        ||((BS.length s == BS.length t) && sameWithReplace s t)
              let !_ = dbg (i, s, exist)
              if exist then i : acc else acc) [] (zip [1..] ss)
  print $ length ans
  putStrLn $ unwords $ map show (reverse ans)
