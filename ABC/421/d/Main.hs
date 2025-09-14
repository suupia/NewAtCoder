{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.List
import           Data.Maybe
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

getDirection :: Char -> (Int, Int)
getDirection c
  | c == 'U' = (-1, 0)
  | c == 'D' = (1, 0)
  | c == 'L' = (0, -1)
  | c == 'R' = (0, 1)
  | otherwise = error "Invalid direction character"

addTuple :: (Int, Int) -> (Int, Int) -> (Int, Int)
addTuple (a, b) (c, d) = (a + c, b + d)

main :: IO ()
main = do
  [rt, ct, ra, ca] <- getIntegers
  [n, m', l'] <- getIntegers
  let m = fromInteger m'
      l = fromInteger l'
  tInfo <- replicateM m $ do
    line <- getLine
    let dir = getDirection (head line)
    let revDir = (-fst dir, -snd dir)
    let count = read (tail line) :: Integer
    return (revDir, count)
  aInfo <- replicateM l $ do
    line <- getLine
    let dir = getDirection (head line)
    let count = read (tail line) :: Integer
    return (dir, count)
  let (rOrigin, cOrigin) = (ra - rt, ca - ct)
  let !_ = dbg ("tInfo", tInfo, "aInfo", aInfo)
  let !_ = dbg ("rOrigin", rOrigin, "cOrigin", cOrigin)

  let merge (ti : tis) (ai : ais) = (fst ti `addTuple` fst ai, minCount) : merge nextTis nextAis
        where
          minCount = min (snd ti) (snd ai)
          nextTis = if snd ti <= minCount then tis else (fst ti, snd ti - minCount) : tis
          nextAis = if snd ai <= minCount then ais else (fst ai, snd ai - minCount) : ais
      merge [] _ = []
      merge _ [] = []

  let merged = merge tInfo aInfo
  let !_ = dbg ("merged", merged)

  let ans =
        foldl'
          ( \(r, c, acc) (dir, count) ->
              ( r + toInteger (fst dir) * toInteger count,
                c + toInteger (snd dir) * toInteger count,
                acc
              )
          )
          (rOrigin, cOrigin, next)
          merged
        where 
          next = 0 -- 実装する
  return ()
