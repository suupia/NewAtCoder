{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array.IArray
import           Data.Array.Unboxed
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

main :: IO ()
main = do
  [n, q] <- getInts
  xs <- getInts
  let initArr = listArray (1, n) (repeat 0) :: UArray Int Int

  (ans, afterArr) <-
    foldM
      ( \(as, arr) xi -> do
          return $
            if xi >= 1
              then (xi : as, arr // [(xi, arr ! xi + 1)])
              else
                let xj = fst . head . sortOn snd . assocs $ arr
                in (xj : as, arr // [(xj, arr ! xj + 1)])
      )
      ([] :: [Int], initArr) 
      xs
  let !_ = dbg ans
  putStrLn . unwords . map show $ reverse ans
