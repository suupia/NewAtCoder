import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List

getInts :: IO [Integer]
getInts = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [x, y, z] <- getInts
  s <- getLine
  let inf = 10 ^ (18 :: Int) :: Integer
      (finalOff, finalOn) = foldl' dpStep (0, inf) s
      dpStep (dpOff, dpOn) c =
        let capsLockOff = if c == 'a' then x else y
            capsLockOn = if c == 'A' then x else y
            newOff = min (dpOff + capsLockOff) (dpOn + z + capsLockOff)
            newOn = min (dpOn + capsLockOn) (dpOff + z + capsLockOn)
         in (newOff, newOn)
      ans = min finalOff finalOn
  print ans
