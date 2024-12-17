{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

import Data.Set qualified as Set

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
  [n, q] <- getInts
  qs <- replicateM q getInts

  foldM_ (\s query -> do
    case query of
      [1, a, b] -> return $ Set.insert (a, b) s
      [2, a, b] -> return $ Set.delete (a, b) s
      [3, a, b] -> do
        putStrLn $ if Set.member (a, b) s && Set.member (b, a) s 
                     then "Yes" 
                     else "No"
        return s
      _ -> error "Invalid")
    Set.empty qs 

