{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Maybe            (fromJust)
import           Data.List             (sortOn)
import qualified Data.Vector as V

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

main :: IO ()
main = do
  [nI, tI] <- getIntegers
  s <- getLine
  xs <- getIntegers
  let n = fromIntegral nI :: Int
      t = tI
      pairsSorted = sortOn fst (zip xs s)                    -- [(x, dir)] by x asc
      posV  = V.fromList (map fst pairsSorted)               -- Vector Integer
      dirV  = V.fromList (map snd pairsSorted)               -- Vector Char
      -- prefix zeros: prefZero[k] = # of '0' in positions [0..k-1]
      prefZero = V.scanl' (\acc ch -> acc + if ch=='0' then 1 else 0) (0::Int) dirV
      limit i r =                                            -- advance r to max with x_r - x_i ≤ 2T
        let xi = posV V.! i
            lim = xi + 2*t
            step j
              | j < n && (posV V.! j) <= lim = step (j+1)
              | otherwise = j
        in step r
      -- two pointers
      go i r acc
        | i >= n = acc
        | otherwise =
            let r' = limit i (max r (i+1))                   -- r' is first index > 有効範囲
                -- ここで prefZero[r'] - prefZero[i] が [i+1 .. r'-1] にある '0' の数
                add = if dirV V.! i == '1'
                        then fromIntegral ((prefZero V.! r') - (prefZero V.! i))
                        else 0
            in go (i+1) r' (acc + add)
      ans = go 0 0 0
  print ans
