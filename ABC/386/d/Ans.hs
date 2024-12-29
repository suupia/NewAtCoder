{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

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
  items <- replicateM m $ do
    [x, y, [c]] <- words <$> getLine
    return (read x, read y, c) :: IO (Int, Int, Char)

  let (_, res) = mapAccumL f maxBound (sort items)
        where
          f acc (_, y, 'B') = (acc, y < acc)
          f acc (_, y, 'W') = (min acc y, True)
          f _ _ = error "Invalid"

  putStrLn $ if and res then "Yes" else "No"
