{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)
import Data.Set qualified as Set

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- [Required]
-- import Data.Array.IArray
-- import Data.Array.Unboxed (UArray)
getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

{-- UDLR --}

up, down, left, right :: (Int, Int)
udlr@[up, down, left, right] = [(-1, 0), (1, 0), (0, -1), (0, 1)] :: [(Int, Int)]

fromUDLR :: Char -> (Int, Int)
fromUDLR d = case d of
  'U' -> up
  'D' -> down
  'L' -> left
  'R' -> right
  _ -> error "Invalid direction"

addPos :: (Int, Int) -> (Int, Int) -> (Int, Int)
addPos (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

{-- Main --}

main :: IO ()
main = do
  [h, w, x, y] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))
  t <- getLine

  let ((x', y'), ans) = foldl' f ((x, y), Set.empty) t
        where
          f (pos, acc) d
            | grid ! (nx, ny) == '#' = (pos, acc)
            | grid ! (nx, ny) == '.' = (v, acc)
            | grid ! (nx, ny) == '@' = (v, Set.insert v acc)
            | otherwise = error "Unexpected character"
            where
              v@(nx, ny) = addPos pos (fromUDLR d)

  putStrLn . unwords . map show $ [x', y', Set.size ans]
