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

  let divMaybe a b
        | b == 0 = Nothing
        | a `mod` b == 0 = Just (a `div` b)
        | otherwise = Nothing

      countHit :: (Integer, Integer) -> (Int, Int) -> Integer -> (Integer, Integer, Integer)
      countHit (r, c) (drI, dcI) cnt =
        let dr = toInteger drI
            dc = toInteger dcI
            r' = r + cnt * dr
            c' = c + cnt * dc
            add =
              case (dr == 0, dc == 0) of
                -- 両方0（静止）
                (True, True) ->
                  if r == 0 && c == 0 then cnt else 0
                -- dr==0, dc≠0（横移動のみ）
                (True, False) ->
                  if r /= 0
                    then 0
                    else case divMaybe (-c) dc of
                      Just k | 1 <= k && k <= cnt -> 1
                      _                           -> 0
                -- dr≠0, dc==0（縦移動のみ）
                (False, True) ->
                  if c /= 0
                    then 0
                    else case divMaybe (-r) dr of
                      Just k | 1 <= k && k <= cnt -> 1
                      _                           -> 0
                -- dr≠0, dc≠0（斜め移動）
                (False, False) ->
                  let k1 = divMaybe (-r) dr
                      k2 = divMaybe (-c) dc
                   in case (k1, k2) of
                        (Just k, Just k') | k == k' && 1 <= k && k <= cnt -> 1
                        _                                                 -> 0
         in (r', c', add)

      step :: (Integer, Integer, Integer) -> ((Int, Int), Integer) -> (Integer, Integer, Integer)
      step (r, c, acc) (dir, cnt) =
        let (r', c', add) = countHit (r, c) dir cnt
         in (r', c', acc + add)

      next :: Integer
      next = 0

      (_, _, answer) =
        foldl' step (rOrigin, cOrigin, next) merged

  print answer
