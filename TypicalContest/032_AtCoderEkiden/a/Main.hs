{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array.IArray
import           Data.Array.Unboxed    (UArray)
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (listArray @UArray b $ concat xs)

calcTime :: UArray (Int, Int) Int -> [Int] -> Int
calcTime grid ps = sum [grid ! (p, i) | (p, i) <- zip ps [1 ..]]

isDiscord :: UArray (Int, Int) Bool -> [Int] -> Bool
-- isDiscord discords ps = any (\(x, y) -> discords ! (x, y)) $ zip ps (tail ps)
isDiscord discords ps = or [discords ! (x, y) | (x, y) <- zip ps (tail ps)]

main :: IO ()
main = do
  [n] <- getInts
  grid <- getIntGrid ((1, 1), (n, n))
  [m] <- getInts
  discords <-
    foldM
      ( \acc _ -> do
          [x, y] <- getInts
          return $ acc // [((x, y), True), ((y, x), True)]
      )
      (listArray ((1, 1), (n, n)) (repeat False) :: UArray (Int, Int) Bool)
      [1 .. m]

  let pss = permutations [1 .. n]
  let ans = if null candidates then -1 else minimum candidates
        where
          candidates = [calcTime grid ps | ps <- pss, not $ isDiscord discords ps]
  print ans
