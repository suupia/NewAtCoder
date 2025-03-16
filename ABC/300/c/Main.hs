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
import Data.Array.IO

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

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

calcCrossSize grid (i, j) = takeWhile (\(a, b) -> inBounds (i + a, j + b) && (grid ! (i + a, j + b) == '#')) [(a, a) | a <- [1..]]
     where inBounds (i, j) = 1 <= i && i <= h && 1 <= j && j <= w
           ((1, 1), (h, w)) = bounds grid

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))
  let n = min h w
  let crossCandidates = [ (i, j) | i <- [1..h], j <- [1..w], and [ inBounds (i + a, j + b) | a <- [-1, 0, 1], b <- [-1, 0, 1] ],
                                    and [grid ! (i + a, j + b) == '#' | a <- [-1, 0, 1], b <- [-1, 0, 1], abs a == abs b ],
                                    and [grid ! (i + a, j + b) == '.' | a <- [-1, 0, 1], b <- [-1, 0, 1], abs a /= abs b ]
                                    ]
                              where inBounds (i, j) = 1 <= i && i <= h && 1 <= j && j <= w
  let !_ = dbg crossCandidates
  let !_ = dbg $ map (length . calcCrossSize grid) crossCandidates
  let ans = rle $ sort $ map (length . calcCrossSize grid) crossCandidates
  let !_ = dbg ans
  ansList <- newArray (1, n) 0 :: IO (IOUArray Int Int)
  foldM_ (\_ (c, l) -> do
            writeArray ansList c l
         ) () ans
  ansList' <- getElems ansList
  let !_ = dbg ansList'
  putStrLn $ unwords $ map show ansList'
