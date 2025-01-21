{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.Unboxed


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

calcNext :: String -> UArray (Int, Int) Int
calcNext s =
  let
    n = length s
    sArr = listArray (0, n - 1) (map ord s) :: UArray Int Int
    initArr = listArray (0, 25) (repeat n) :: UArray Int Int
    update (i, c) arr = arr // [(c - ord 'a', i)]
    resArr = scanr update initArr (assocs sArr)
  in
    listArray ((0, 0), (n, 25)) (concatMap elems resArr)

main :: IO ()
main = do
  [n, k] <- getInts
  s <- getLine
  let nex = calcNext s
  let ans = reverse $ greedy (-1) "" 0
        where greedy j res i
                | i == k = res
                | otherwise = greedy newJ (nextChar : res) (i + 1)
                where valid c = (n - (nex ! (j + 1, ord c - ord 'a'))) >= (k - i)
                      nextChar = head [c | c <- ['a'..'z'], valid c]
                      newJ = nex ! (j + 1, ord nextChar - ord 'a')
  putStrLn ans

