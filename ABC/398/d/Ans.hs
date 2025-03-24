{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List             (unfoldr)
import qualified Data.Set              as Set

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

type Position = (Int, Int)
type State = (Position, Position, Set.Set Position, String)

direction :: Char -> Position
direction 'N' = (1, 0)
direction 'E' = (0, -1)
direction 'S' = (-1, 0)
direction 'W' = (0, 1)
direction _   = error "Invalid direction"

move :: Position -> Char -> Position
move (x, y) d = let (dx, dy) = direction d in (x + dx, y + dy)

processDirections :: State -> String -> State
processDirections state [] = state
processDirections ((br, bc), (pr, pc), grid, acc) (d : ds) =
  let newGrid = Set.insert (br, bc) grid
      (nbr, nbc) = move (br, bc) d
      updatedGrid = Set.insert (nbr, nbc) newGrid
      (npr, npc) = move (pr, pc) d
      isSmoked = Set.member (npr, npc) updatedGrid
      newAcc = (if isSmoked then '1' else '0') : acc
   in processDirections ((nbr, nbc), (npr, npc), updatedGrid, newAcc) ds

main :: IO ()
main = do
  [_, r, c] <- getInts
  s <- getLine
  let initialState = ((0, 0), (r, c), Set.empty, "")
      (_, _, _, acc) = processDirections initialState s
  putStrLn $ reverse acc
