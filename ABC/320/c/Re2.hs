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

  let f slot1 slot2 slot3 c next before accumDelay cur 
         | next == 0 =
             let index = getIndex c slot1
                 delay = if before == index then 0 else n
             in f slot1 slot2 slot3 c (next + 1) index (accumDelay + delay) (max cur (index + accumDelay))
         | next == 1 =
             let index = getIndex c slot2
                 delay = if before == index then 0 else n
             in f slot1 slot2 slot3 c (next + 1) index (accumDelay + delay) (max cur (index + accumDelay))
         | next == 2 =
             let index = getIndex c slot3
                 delay = if before == index then 0 else n
             in f slot1 slot2 slot3 c (next + 1) index (accumDelay + delay) (max cur (index + delay))
         | otherwise = cur 
  let slots = permutations [s1, s2, s3]

  let !_ = dbg $ "debug"
  let safeMinimum xs = if null xs then -1 else minimum xs
  let ans = safeMinimum [ f slot1 slot2 slot3 c 0 (-1) 0 0 | sss <- slots,  c <- [0..9], canLine c, let [slot1, slot2, slot3] = sss]


  -- debug
  let !_ = dbg ("s1", "s2", "s3", s1, s2, s3)
  let !_ = dbg $ zip [0..] s1
  let !_ = dbg ("getPair", getPair 8 s1, getPair 8 s2, getPair 8 s3)
  let !_ = dbg ("getIndex", getIndex 8 s1, getIndex 8 s2, getIndex 8 s3)
  let !_ = dbg ("f", f s1 s2 s3 8 0 (-1) 0 0)
  print ans
