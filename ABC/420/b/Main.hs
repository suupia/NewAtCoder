{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array.IArray
import           Data.Array.Unboxed    (UArray)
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

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

main :: IO ()
main = do
  [n, m] <- getInts
  votes <- getCharGrid ((1, 1), (n, m))
  let scores =
        foldl
          ( \accScore j ->
              let zeroCount = length $ filter (== '0') [votes ! (i, j) | i <- [1 .. n]]
                  oneCount = length $ filter (== '1') [votes ! (i, j) | i <- [1 .. n]]
                  winnerIndexies
                    | zeroCount == 0 || oneCount == 0 = [1 .. n]
                    | zeroCount < oneCount =
                        filter (\i -> votes ! (i, j) == '0') [1 .. n]
                    | otherwise = filter (\i -> votes ! (i, j) == '1') [1 .. n]
               in foldl (\acc i -> acc // [(i, acc ! i + 1)]) accScore winnerIndexies
          )
          (listArray (1, n) (repeat 0) :: UArray Int Int)
          [1 .. m]
  let !_ = dbg scores
  let winners = filter (\i -> scores ! i == maximum (elems scores)) [1 .. n]
  putStrLn $ unwords $ map show winners
