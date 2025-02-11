{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Sequence (Seq (Empty, (:<|), (:|>)), (<|), (|>))
import Data.Sequence qualified as Seq
import Data.Foldable (toList)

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

main :: IO ()
main = do
  n <- readLn :: IO Int
  as <- getInts
  let s = Empty :: Seq Int
  putStrLn $ unwords $ map show $ toList $ solve s $ zip as [1..n]

solve :: Seq Int -> [(Int,Int)] -> Seq Int
solve s [] = s
solve s ((a,i):ais) = solve s1 ais
  where
    s1 = Seq.insertAt (a-1) i s
