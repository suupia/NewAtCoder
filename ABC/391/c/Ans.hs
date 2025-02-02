{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IO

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
  queries <- replicateM q getInts
  
  initHatoPoss <- newListArray (1, n) [1..n] :: IO (IOUArray Int Int)
  initHatoCounts <- newListArray (1, n) (repeat 1) :: IO (IOUArray Int Int)

  foldM_ (\(hatoPoss, hatoCounts, ans :: Int) query -> do
    case query of
      [1, p, postHatoPos] -> do
        preHatoPos <- readArray hatoPoss p
        preCountBefore <- readArray hatoCounts preHatoPos 
        preCountAfter <- readArray hatoCounts postHatoPos 
        let preDupCount = fromEnum (preCountBefore > 1) + fromEnum (preCountAfter > 1)
        let !_ = dbg ("preCountBefore", preCountBefore, "preCountAfter", preCountAfter, "preDupCount", preDupCount)

        writeArray hatoPoss p postHatoPos 
        writeArray hatoCounts preHatoPos (preCountBefore - 1) 
        writeArray hatoCounts postHatoPos (preCountAfter + 1)

        postCountBefore <- readArray hatoCounts preHatoPos 
        postCountAfter <- readArray hatoCounts postHatoPos 
        let postDupCount = fromEnum (postCountBefore > 1) + fromEnum (postCountAfter > 1)
        let !_ = dbg ("postCountBefore", postCountBefore, "postCountAfter", postCountAfter, "postDupCount", postDupCount)

        let diff = postDupCount - preDupCount
        let nextAns = ans + diff
        let !_ = dbg ("diff", diff, "nextAns", nextAns)
        return (hatoPoss, hatoCounts, nextAns)
      [2] -> do
        print ans
        return (hatoPoss, hatoCounts, ans)
      _ -> error "invalid query"
    ) (initHatoPoss, initHatoCounts, 0) queries

