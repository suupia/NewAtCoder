{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List (foldl')

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, k] <- getInts
  ps <- getInts
  -- pos[v] = index where value v appears
  let pos = IM.fromList (zip ps [1..n])
      idx v = pos IM.! v

  -- initial window for values [1..k]
  let s0 = IS.fromList [ idx v | v <- [1..k] ]
      ans0 = IS.findMax s0 - IS.findMin s0

  -- slide windows: remove value t, add value t+k  (t = 1..n-k)
  let steps = zip [1..n-k] [k+1..n]
      (_, best) =
        foldl' (\(s, bestAns) (remV, addV) ->
                  let s'    = IS.insert (idx addV) (IS.delete (idx remV) s)
                      span' = IS.findMax s' - IS.findMin s'
                  in (s', min bestAns span'))
               (s0, ans0)
               steps

  print best
