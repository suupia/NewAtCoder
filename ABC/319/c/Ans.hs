{-# LANGUAGE CPP #-}
import Control.Monad
import Data.Array
import Data.List
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

type Grid = Array Int Int

linesToCheck :: [[Int]]
linesToCheck =
  [ [0,1,2], [3,4,5], [6,7,8]  -- rows
  , [0,3,6], [1,4,7], [2,5,8]  -- columns
  , [0,4,8], [2,4,6]           -- diagonals
  ]

-- Given the order of cell reveals, check if it leads to disappointment
isDisappointing :: Grid -> [Int] -> Bool
isDisappointing grid revealOrder = any checkLine linesToCheck
  where
    -- When each cell is revealed (index = cell pos, value = order index)
    revealMap = array (0,8) $ zip revealOrder [0..]

    checkLine [a,b,c] =
      let va = grid ! a
          vb = grid ! b
          vc = grid ! c
          oa = revealMap ! a
          ob = revealMap ! b
          oc = revealMap ! c
      in (va == vb && oa < oc && ob < oc) ||
         (va == vc && oa < ob && oc < ob) ||
         (vb == vc && ob < oa && oc < oa)
    checkLine _ = False

main :: IO ()
main = do
  cells <- concat <$> replicateM 3 getInts
  let grid = listArray (0,8) cells
      perms = permutations [0..8]
      total = length perms
      notDisappointing = length $ filter (not . isDisappointing grid) perms
      ans = fromIntegral notDisappointing / fromIntegral total :: Double
  print ans
