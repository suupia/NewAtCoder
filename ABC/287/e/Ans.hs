{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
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

-- Longest Common Prefix (LCP)
lcp :: Eq a => [a] -> [a] -> Int
lcp xs ys = length $ takeWhile id $ zipWith (==) xs ys

main :: IO ()
main = do
  n <- getInt
  ss <- replicateM n getLine
  let ss' = sort $ zip ss ([1..] :: [Int])  -- Sort strings with their original indices

  -- Prepare adjacent strings for LCP calculation
  let front = zipWith (\_ (s, i) -> Just (s, i)) ss' (tail ss') ++ [Nothing]
  let back = Nothing : zipWith (\(s, i) _ -> Just (s, i)) (init ss') ss'

  -- Calculate results
  let ans = zipWith3 (\(s, i) fs bs -> 
            let lcpFront = maybe 0 (lcp s . fst) fs
                lcpBack = maybe 0 (lcp s . fst) bs
            in (max lcpFront lcpBack, i))
          ss' front back

  mapM_ (print . fst) $ sortOn snd ans
