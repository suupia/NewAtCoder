{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- | Convert a number into its digits in a given base (most significant digit first)
digitsInBase :: Integer -> Int -> [Int]
digitsInBase 0 _    = [0]
digitsInBase n base = go n []
  where
    b = toInteger base
    go 0 acc = acc
    go x acc =
      let (q, r) = x `quotRem` b
       in go q (fromInteger r : acc)

main :: IO ()
main = do
  [n, k, x] <- getInts
  ss <- replicateM n getLine
  let sList = listArray (0, n - 1) (sort ss)
  let !_ = dbg sList
  let basedX = reverse $ digitsInBase (fromIntegral x) n
  let !_ = dbg basedX
  let basedX' = replicate (k - length basedX) 0 ++ basedX
  let !_ = dbg basedX'
  let ans = concatMap (sList !) basedX'
  putStrLn ans
