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

toDigits :: Int -> Int -> [Int]
toDigits _ 0 = [0]
toDigits b n = reverse (go n)
  where
    go 0 = []
    go x = let (q, r) = x `divMod` b in r : go q

fromDigits :: Int -> [Int] -> Int
fromDigits b = foldl' (\acc d -> acc * b + d) 0

-- ソートした数字の整数値に変換（ゼロパディング）
normalize :: Int -> String -> Int
normalize n str = fromDigits 10 . sort . map digitToInt $ replicate (n - length str) '0' ++ str

main :: IO ()
main = do
  [n] <- getInts
  s <- BS.unpack <$> BS.getLine

  let sNorm = normalize n s :: Int
  let ss =
        [ i * i
        | i <- takeWhile (\x -> x * x < 10 ^ n) [0 :: Int ..]
        , let sq = i * i
              sqNorm = normalize n (show sq)
        , sqNorm == sNorm
        ]

  let !_ = dbg ("matching squares", ss)
  print $ length ss
