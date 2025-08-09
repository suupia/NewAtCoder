{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array
import           Data.Array.IO
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

nextpos pos "U" = (fst pos, snd pos + 1)
nextpos pos "D" = (fst pos, snd pos - 1)
nextpos pos "L" = (fst pos - 1, snd pos)
nextpos pos "R" = (fst pos + 1, snd pos)

main :: IO ()
main = do
  [n, q] <- getInts
  qs <- replicateM q getLine
  arr <- newListArray (1, n + q) (repeat (0, 0)) :: IO (IOArray Int (Int, Int))
  forM_ [1 .. n] $ \i -> do
    writeArray arr i (n - (i - 1), 0)
  foldM_
    ( \cur line -> do
        let queryType = read $ head $ words line :: Int
        case queryType of
          1 -> do
            let dir = last $ words line :: String
            curPos <- readArray arr cur 
            let nextPos = nextpos curPos dir
            writeArray arr (cur + 1) nextPos
            let !_ = dbg $ "cur: " ++ show cur ++ " Moving from " ++ show curPos ++ " to " ++ show nextPos
            return (cur + 1) 
          2 -> do
            let readIndex = read $ last $ words line :: Int
            readPos <- readArray arr (cur - (readIndex - 1))
            let !_ = dbg $ "cur: " ++ show cur ++ " Reading position at index " ++ show readIndex ++ ": " ++ show readPos
            putStrLn $ unwords [show . fst $ readPos, show . snd $ readPos]
            return cur 
          _ -> return cur
    )
    (n :: Int)
    qs

