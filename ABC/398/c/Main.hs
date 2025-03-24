{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

-- rle :: Eq a => [(Int, a)] -> [((Int, a), Int)]
-- rle =  map (\x -> (head x, length x)) . group

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe xs = Just (last xs)


main :: IO ()
main = do
  [n] <- getInts
  infos <- zip [1..n] <$> getInts
  let as = sort . map snd $ infos 
  let rles = rle as
  let uniques = filter (\(_, c) -> c == 1) rles
  let !_ = dbg uniques
  let ansNum = case lastMaybe uniques of
        Just (x, _) -> x
        Nothing -> -1 
  let ansIndex = if ansNum /= -1 then fst . head . filter (\(_, a) -> a == ansNum) $ infos else -1
  print ansIndex


