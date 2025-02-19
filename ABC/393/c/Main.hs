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
  [n, m] <- getInts
  uvs <- replicateM m $ do
    [u, v] <- getInts
    return (u, v)

  let (_ , ans) = foldl' (\(hashMap, acc) (u, v) -> do
        let u' = min u v
        let v' = max u v
        if u' == v' 
        then (hashMap, acc + 1)
        else if HM.member (u', v') hashMap 
        then (hashMap, acc + 1)
        else (HM.insert (u', v') 1 hashMap, acc) 
        ) (HM.empty, 0) uvs
  
  print ans 

