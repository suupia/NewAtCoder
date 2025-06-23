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

convert :: String -> [Int]
convert = map digitToInt

-- 各リールにおいて、c の出現位置（最も早く現れる位置）を返す
getIndex :: Int -> [Int] -> Int
getIndex c xs = maybe maxBound fst (find ((== c) . snd) (zip [0..] xs))

-- xs内の重複数を数えて、n または 2n を加える
adjustForDuplicates :: Int -> [Int] -> Int
adjustForDuplicates n xs =
  let dupCount = maximum (map length (group (sort xs)))
      penalty = case dupCount of
                  3 -> 2 * n
                  2 -> n
                  _ -> 0
  in maximum xs + penalty

main :: IO ()
main = do
  [n] <- getInts
  s1 <- convert <$> getLine
  s2 <- convert <$> getLine
  s3 <- convert <$> getLine

  let candidates = 
        [ adjustForDuplicates n [getIndex d s1, getIndex d s2, getIndex d s3]
        | d <- [0..9]
        , all (elem d) [s1, s2, s3]
        ]

  print $ if null candidates then -1 else minimum candidates
