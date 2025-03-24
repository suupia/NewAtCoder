{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array.IO
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)
import           Data.Set qualified as Set

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

direction :: Char -> (Int, Int)
direction 'N' = (1, 0)
direction 'E' = (0, -1)
direction 'S' = (-1, 0)
direction 'W' = (0, 1)

move :: (Int, Int) -> Char -> (Int, Int)
move (x, y) d = let (dx, dy) = direction d in (x + dx, y + dy)

main :: IO ()
main = do
  [n, r, c] <- getInts
  s <- getLine
  -- let m = 2 * n + 1
  -- initGrid <- return Set.empty :: IO (Set.Set (Int, Int))
  let initGrid = Set.empty
  ans <-
    foldM
      ( \((br, bc), (pr, pc), grid, acc) d -> do
          -- let !_ = dbg (br, bc, pr, pc, d)
          -- writeArray grid (br, bc) '#'
          let afterGrid = Set.insert (br, bc) grid
          let (nextBr, nextBc) = move (br, bc) d
          -- writeArray grid (nextBr, nextBc) '#'
          let afterGrid' = Set.insert (nextBr, nextBc) afterGrid
          let (nextPr, nextPc) = move (pr, pc) d
          -- cell <- readArray grid (nextPr, nextPc)
          let cell = if Set.member (nextPr, nextPc) afterGrid' then '#' else '.'
          let isSmoked = cell == '#'
          let nextAcc = if isSmoked then '1' : acc else '0' : acc
          -- let !_ = dbg (nextBr, nextBc, nextPr, nextPc, cell, isSmoked, nextAcc)
          return ((nextBr, nextBc), (nextPr, nextPc), afterGrid', nextAcc)
      )
      ((0, 0), (r, c), initGrid, [] :: String)
      s
  let ((br, bc), (pr, pc), _, acc) = ans
  let !_ = dbg acc
  putStrLn $ reverse acc
