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

rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

convert :: String -> [Int]
convert s = map digitToInt s

main :: IO ()
main = do
  [n] <- getInts
  s1 <- convert <$> getLine
  s2 <- convert <$> getLine
  s3 <- convert <$> getLine
  let canLine c = all (\s -> c `elem` s) [s1, s2, s3]
  let getPair c ss =  find ((== c) . snd) (zip [0.. ] ss) :: Maybe (Int, Int) 
  let getIndex c ss =  fst $  maybe (maxBound, maxBound) (\(i, j) -> (i, j)) (getPair c ss)
  -- let f c k =  c + (k - 1) * n :: Int
  -- let solve xs = maximum $ map (uncurry f) $ rle . sort $ xs
  -- let ans = minimum [ solve xs | i <- [0..9], canLine i, let xs = map (getIndex i) [s1, s2, s3]]

  let f slot1 slot2 slot3 c next cur 
             | next == 0 = let !_ = dbg (0, getIndex c slot1) in f slot1 slot2 slot3 c (next + 1) (max cur (getIndex c slot1))
             | next == 1 = let !_ = dbg (1, getIndex c slot2) in f slot1 slot2 slot3 c (next + 1) (max cur (getIndex c slot2))
             | next == 2 = let !_ = dbg (2, getIndex c slot3) in f slot1 slot2 slot3 c (next + 1) (max cur (getIndex c slot3))
             | otherwise = cur

  let slots = permutations [s1, s2, s3]
  let !_ = dbg $ "debug"
  let debugAnss = [ f slot1 slot2 slot3 c 0 0 | sss <- slots,  c <- [0..9], canLine c, let [slot1, slot2, slot3] = sss]
  let !_ = dbg $  debugAnss
  let !_ = dbg $ ("s1", "s2" , "s3", s1, s2, s3)
  let !_ = dbg $ ("canline indi", 0 `elem` s1, 0 `elem` s2, 0 `elem` s3)
  let !_ = dbg $ ("canLine", canLine 0, canLine 1, canLine 2, canLine 3, canLine 4, canLine 5, canLine 6, canLine 7, canLine 8, canLine 9)
  let !_ = dbg $ "debug end"
  let safeMinimum xs = if null xs then -1 else minimum xs
  let ans = safeMinimum [ f slot1 slot2 slot3 c 0 0 | sss <- slots,  c <- [0..9], canLine c, let [slot1, slot2, slot3] = sss]


  -- debug
  let !_ = dbg ("s1", "s2", "s3", s1, s2, s3)
  let !_ = dbg $ zip [0..] s1
  let !_ = dbg ("getPair", getPair 8 s1, getPair 8 s2, getPair 8 s3)
  let !_ = dbg ("getIndex", getIndex 8 s1, getIndex 8 s2, getIndex 8 s3)
  print ans

