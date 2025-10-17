{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS

getN :: IO Integer
getN = do
  bs <- BS.getLine
  let Just (x, _) = BS.readInteger bs
  return x

buildPal :: Int -> String -> String
buildPal d half =
  if odd d
     then half ++ tail (reverse half)  -- 奇数桁: 中央を重複させない
     else half ++ reverse half         -- 偶数桁: そのまま反転

main :: IO ()
main = do
  n0 <- getN
  if n0 == 1 then print (0 :: Int) else do
    let go :: Integer -> Int -> IO ()
        go n d =
          let x   = (d + 1) `div` 2                    -- 上位桁数
              cnt = 9 * (10 ^ toInteger (x - 1))     -- d桁の回文の個数
          in if n <= cnt
               then do
                 -- d桁ブロック内の (0-based) 番号
                 let k = n - 1
                     y = (10 ^ toInteger (x - 1)) + k  -- 上位x桁の値
                     half = show y
                 putStrLn (buildPal d half)
               else go (n - cnt) (d + 1)

    -- 0 は特別ケースとして消費済みなので、以降は「正の回文数の (n0-1) 番目」
    go (n0 - 1) 1
