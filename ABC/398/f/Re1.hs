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

rleBS :: BS.ByteString -> [(Char, Int)]
rleBS = map (\x -> (BS.head x, BS.length x)) . BS.group

main :: IO ()
main = do
  s <- BS.getLine
  let rles = rleBS s
  let (lastC, cCount) = last $ rles
  let !_ = dbg (lastC, cCount)
  let backS = dropWhile (== lastC) $ BS.reverse s 
  let !_ = dbg backS
  let ans = s ++ backS
  putStrLn ans
