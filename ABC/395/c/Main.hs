{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.HashMap.Strict qualified as HM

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
  as <- getInts
  let as' = zip [1..] as
  let ansMap = foldl' (\accMap (i, a) -> 
                if HM.member a accMap 
                then 
                  let (socre, lastI) = accMap HM.! a
                  in HM.insert a (min socre (i - lastI + 1), i) accMap
                else 
                  HM.insert a (maxBound :: Int, i) accMap
              ) HM.empty as'
  let !_ = dbg ansMap
  let !_ = dbg $ map fst $ HM.elems ansMap
  let ans = let score = minimum $ map fst $ HM.elems ansMap 
            in if score == maxBound then -1 else score
  print ans
