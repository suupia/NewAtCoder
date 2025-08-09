{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Map.Strict qualified as M
import Data.Set qualified as S

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

solve = do
  [n, m] <- getInts
  as <- getInts
  bs <- getInts
  let !_ = dbg ("n", n)
      !_ = dbg ("m", m)
      !_ = dbg ("as", as)
      !_ = dbg ("bs", bs)
  when (n /= length as) $ error "n does not match length of as"
  when (n /= length bs) $ error "n does not match length of bs"
  when (m <= 0) $ error "m must be positive"
  let as' = map (`mod` m) as 
      bs' = map (`mod` m) bs
      -- appearAs = accumArray (+) 0 (0, m - 1) (map (,1) as')
      -- appearBs = accumArray (+) 0 (0, m - 1) (map (,1) bs')
      appearAs = M.fromListWith (+) [(a, 1) | a <- as']
      appearBs = M.fromListWith (+) [(b, 1) | b <- bs']
      !_ = dbg ("appearAs", appearAs)
      !_ = dbg ("appearBs", appearBs)
      appearMs = S.toList $ S.fromList $  map fst (M.toList appearAs) ++ map fst (M.toList appearBs)
      !_ = dbg ("appearMs", appearMs)
  let ans = sum [ i * abs (ac - bc) | i <- appearMs, let ac = M.findWithDefault 0 i appearAs, let bc = M.findWithDefault 0 ((m - i) `mod` m) appearBs]
  let !_ = dbg  [ i * abs (ac - bc) | i <- appearMs, let ac = M.findWithDefault 0 i appearAs, let bc = M.findWithDefault 0 ((m - i) `mod` m) appearBs]
  let !_ = dbg  [ (ac , bc) | i <- appearMs, let ac = M.findWithDefault 0 i appearAs, let bc = M.findWithDefault 0 ((m - i) `mod` m) appearBs]
  let !_ = dbg  [ abs (ac - bc) | i <- appearMs, let ac = M.findWithDefault 0 i appearAs, let bc = M.findWithDefault 0 ((m - i) `mod` m) appearBs]
  -- let !_ = dbg  [ (ac, bc) | a <- M.toList appearAs, let ac = M.findWithDefault 0 (fst a) appearAs, let bc = M.findWithDefault 0 (m - ac `mod` m) appearBs]
  let ans1 =  sum [ i * abs (ac - bc) | i <- appearMs, let ac = M.findWithDefault 0 i appearAs, let bc = M.findWithDefault 0 ((m - i) `mod` m) appearBs]
  let ans2 =  sum [ i * abs (ac - bc) | i <- appearMs, let bc = M.findWithDefault 0 i appearBs, let ac = M.findWithDefault 0 ((m - i) `mod` m) appearAs]
  let !_ = dbg ("ans1", ans1)
      !_ = dbg ("ans2", ans2)
  let offSetAs = sum [ i * min ac bc | i <- appearMs, let ac = M.findWithDefault 0 i appearAs, let bc = M.findWithDefault 0 ((m - i) `mod` m) appearBs]
  let offSetBs = sum [ i * min bc ac | i <- appearMs, let bc = M.findWithDefault 0 i appearBs, let ac = M.findWithDefault 0 ((m - i) `mod` m) appearAs]
  let !_ = dbg ("offSetAs", offSetAs)
      !_ = dbg ("offSetBs", offSetBs)
  let sumAs = sum [i * ac | i <- appearMs, let ac = M.findWithDefault 0 i appearAs]
  let sumBs = sum [i * bc | i <- appearMs, let bc = M.findWithDefault 0 i appearBs]
  let !_ = dbg ("sumAs", sumAs)
      !_ = dbg ("sumBs", sumBs)
  let !_ = dbg ("ans", ans)
  let ans = sumAs + sumBs - offSetAs - offSetBs
  print ans
  

main :: IO ()
main = do
  [t] <- getInts
  foldM (\_ _ -> solve) () [1..t]
