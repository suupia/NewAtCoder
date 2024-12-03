{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List as List
import           Data.Maybe
import           Debug.Trace (traceShow)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = List.unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

{-- Main --}

getLength :: (Char, Int) -> (Char, Int) -> Int
getLength ('1', cnt1) ('2', cnt2) = min cnt1 cnt2 * 2 + 1
getLength _ _ = 1

-- Process the encoded list
f :: [(Char, Int)] -> [Int]
f ((c1, cnt1):(c2, 1):(c3, cnt3):rest)
  | c2 == '/' = getLength (c1, cnt1) (c3, cnt3) : f ((c2, 1):(c3, cnt3):rest)
f (_:rest) = f rest
f _ = [1]

-- Main function
main :: IO ()
main = do
  n <- readLn :: IO Int
  s <- getLine
  let s' = '0' : s ++ "0"  -- Add guards to the string
  let r = rle s'           -- Run-length encoding
  print $ maximum $ f r
