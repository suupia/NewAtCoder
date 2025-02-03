{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.Unboxed
import Data.Array.IArray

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
  events <- replicateM q getInts

  foldM_ (\acc event -> do
    case event of
      [1, x] -> do
        let before = acc ! x
        return $ acc // [(x, before + 1)]
      [2, x] -> do
        let before = acc ! x
        return $ acc // [(x, before + 2)]
      [3, x] -> do
        let isOut = acc ! x >= 2
        putStrLn $ if isOut then "Yes" else "No"
        return acc
      _ -> throwIO $ AssertionFailed "invalid event"
    
    ) (listArray (0,n) (repeat 0 :: [Int]) :: UArray Int Int) events
