{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Control.Monad.State.Strict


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

isInCircle :: Int -> Int -> Int -> Bool
isInCircle r x y = (2 * x + 1) ^ (2 :: Int) + (2 * y + 1) ^ (2 :: Int) <= 4 * r ^ (2 :: Int)

solve :: Int -> Int
solve r =
  let origin = 1
      edge = (r - 1)
      fan = go 1 (r - 1) 0
        where
          -- 尺取り法
          go x up acc
            | isInCircle r x 1 =
                let newUp = head $ dropWhile (not . isInCircle r x) [up, up - 1 .. 1]
                in go (x + 1) newUp (acc + newUp)
            | otherwise = acc 
  in origin + edge * 4 + fan * 4

main :: IO ()
main = do
    r <- getInt
    print $ solve r
