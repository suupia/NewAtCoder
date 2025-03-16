{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.Unboxed
import Data.Array.IArray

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

getDirection :: Char -> (Int, Int)
getDirection c 
  | c == 'U' = (0, 1)
  | c == 'D' = (0, -1)
  | c == 'L' = (-1, 0)
  | c == 'R' = (1, 0)
  | otherwise = error "!?"


main :: IO ()
main = do
  [n, m, h, k] <- getInts
  ss <- getLine
  infos <- replicateM m $ do
    [a, b] <- getInts
    return (a, b)
  let initialState = Just ((0, 0), h)
  let initItems = listArray ((1, 1), (n, n)) (repeat False) :: UArray (Int, Int) Bool
  let items = initItems // [(i, True) | i <- infos] 
  let ans = foldl' f initialState ss
              where 
                f :: Maybe ((Int, Int), Int) -> Char -> Maybe ((Int, Int), Int)
                f Nothing _ = Nothing
                f (Just ((x, y), currentHp)) s = 
                  let (dx, dy) = getDirection s
                      nx = x + dx
                      ny = y + dy
                      nh = if items ! (nx, ny) then h else h - 1 
                  in if nh < 0 then Nothing else Just ((nx, ny), nh)
  putStrLn $ if isJust ans then "Yes" else "No"
