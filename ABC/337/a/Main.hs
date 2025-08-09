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

main :: IO ()
main = do
  [n] <- getInts
  xys <- replicateM n $ do
    [x, y] <- getInts
    return (x, y)
  let tScore = sum . map fst $ xys
      aScore = sum . map snd $ xys
      res 
        | tScore > aScore = "Takahashi"
        | tScore < aScore = "Aoki"
        | otherwise = "Draw"
  putStrLn res
