{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array
import qualified Data.ByteString.Char8 as BS
import           Data.Maybe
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
  [n, q] <- getInts
  as <- getInts
  qs <- replicateM q getInts
  let ss = listArray (0, n) (scanl (+) 0 as)
  let !_ = dbg ss
  foldM_
    ( \d query -> do
        case query of
          [1, c] -> return $ (d + c) `mod` n
          [2, l, r] -> do
            let l' = (l - 1 + d) `mod` n
            let r' = (r - 1 + d) `mod` n
            let res =
                  if l' <= r'
                    then ss ! (r' + 1) - ss ! l'
                    else (ss ! n - ss ! l') + (ss ! (r' + 1) - ss ! 0)
            print res
            return d
          _ -> error "Invalid"
    )
    0
    qs
