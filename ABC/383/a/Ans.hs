{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import           Control.Monad
import           Control.Exception
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Data.Maybe
import           Debug.Trace (traceShow)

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

main :: IO ()
main = do
  n <- getInt
  tvs <- replicateM n $ do
    [t, v] <- getInts
    return (t, v)
  let (_, ans) = foldl' (\(preT, acc) (t, v) -> 
                           let deltaT = t - preT
                               nextAcc = max (acc - deltaT) 0 + v
                           in (t, nextAcc)) 
                        (0, 0) tvs
  print ans
