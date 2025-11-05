{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.Array.IArray            as IA
import           Data.Array.Unboxed           (UArray)
import           Data.Bool
import qualified Data.ByteString.Char8        as BS
import           Data.Char
import           Data.Ix                      (Ix)
import qualified Data.List                    as L
import           Data.Maybe
import qualified Data.Vector                  as V
import qualified Data.Vector.Algorithms.Intro as VAIT
import qualified Data.Vector.Unboxed          as VU
import           Debug.Trace                  (traceShow)

-- {{{ IO

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

printYn :: Bool -> IO ()
printYn = putStrLn . bool "No" "Yes"

-- }}}

-- {{{ Bound Search (半開区間 [lo,hi))

-- 最小の x∈[lo,hi) で f x が True。無ければ hi。
lowerBound :: (Integral a) => a -> a -> (a -> Bool) -> a
lowerBound lo hi f = go lo hi
  where
    go l r
      | l >= r = r
      | otherwise =
          let m = (l + r) `div` 2
           in if f m then go l m else go (m + 1) r

-- }}}

-- {{{ Debug

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- }}}

main :: IO ()
main = do
  [n, a, b] <- getInts
  s <- getLine

  -- prefix sums for 'a' と 'b'
  let as = VU.scanl' (+) 0 . VU.fromList $ map (\c -> if c == 'a' then 1 else 0) s
      bs = VU.scanl' (+) 0 . VU.fromList $ map (\c -> if c == 'b' then 1 else 0) s
  -- as, bs の長さは n+1（as!i は先頭から i 文字の個数）

  -- 各 l に対して二分探索
  let counts =
        [ let al = lowerBound i n (\k -> (as VU.! (k + 1) - as VU.! i) >= a) -- A 以上になる最小 r
              bl = lowerBound i n (\k -> (bs VU.! (k + 1) - bs VU.! i) >= b) -- B 以上になる最小 r
           in if al == n then 0 else max 0 (bl - al)
          | i <- [0 .. n - 1]
        ]

  print (sum counts)
