{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array
import           Data.Bits
import qualified Data.ByteString.Char8 as BS
import           Data.List
import           Data.Maybe
import qualified Data.Set              as Set
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, m, k] <- getInts
  infos <- replicateM m $ do
    inputInfo <- getLine
    let c = read (head (words inputInfo)) :: Int
    let as = map read (init $ tail (words inputInfo)) :: [Int]
    let r = last (words inputInfo)
    let r' = r == "o"
    -- let !_ = dbg (c, as, r, r')
    return (c, as, r')

  let !_ = dbg ("infos:", infos)

  let isValid as r bitMask = r == actualResult
        where
          popBits = map (+1) $ filter (testBit bitMask) [0 .. n - 1]
          includedCount = length $ filter (`elem` popBits) as
          actualResult = includedCount >= k
          -- !_ = dbg ("as:", as, "r:", r, "bitMask:", bitMask, "popBits:", popBits, "includedCount:", includedCount, "actualResult:", actualResult)
  
  let validCombinations = filter (\bitMask -> all (\(c, as, r) -> isValid as r bitMask) infos) ([0 .. (1 `shiftL` n) - 1] :: [Int])
  print $ length validCombinations
