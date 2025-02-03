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

f m a cur 
  | a * a == m = 2 * cur + 1
  | a * a > m = 2 * cur
  | otherwise = if m `mod` a == 0
                then f m (a + 1) (cur + 1) 
                else f m (a + 1) cur

-- メモ化したいが...
fList = map f [1..]

divTwo :: Int -> Integer
divTwo m = f m 1 0

test :: IO ()
test = do
  let m = 3
  let !_ = dbg ("expected: 2", "actual: ", divTwo m, "[Result]", divTwo m == 2)

  let m = 4
  let !_ = dbg ("expected: 3", "actual: ", divTwo m, "[Result]", divTwo m == 3)
  
  let m = 6
  let !_ = dbg ("expected: 4", "actual: ", divTwo m, "[Result]", divTwo m == 4)

  return ()


main :: IO ()
main = do
  test
  n <- getInt
  let idx = [1..n-1]
  -- let !_ = dbg $ map divTwo idx
  let !as = map divTwo idx
  let !bs = map divTwo (reverse idx)
  let xs = zipWith (*) as bs
  let ans = sum xs
  print ans
