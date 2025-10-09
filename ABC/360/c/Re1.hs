{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.List
import           Data.Maybe
import           Data.Ord
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n] <- getInts
  as <- getInts
  ws <- getInts
  let xs =
        map
          ( ( (\w -> if length w == 1 then 0 else sum . tail $ w)
                . sortOn Down
            )
              . map snd
          )
          (groupBy (\a b -> fst a == fst b) (sort $ zip as ws))
  print $ sum xs
