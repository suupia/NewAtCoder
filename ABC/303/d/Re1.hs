import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Integer]
getInts = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [x, y, z] <- getInts
  s <- getLine 
  let inf = 10^18 :: Integer
      (finalOff, finalOn) = foldl' (dpStep x y z) (0, inf) s
      ans = min finalOff finalOn
  print ans

dpStep :: Integer -> Integer -> Integer -> (Integer, Integer) -> Char -> (Integer, Integer)
dpStep x y z (dpOff, dpOn) c =
  let capsLockOff = if c == 'a' then x else y
      capsLockOn  = if c == 'A' then x else y 
      newOff = min (dpOff + capsLockOff) (dpOn + z + capsLockOff)
      newOn  = min (dpOn + capsLockOn)  (dpOff + z + capsLockOn)
  in (newOff, newOn)
