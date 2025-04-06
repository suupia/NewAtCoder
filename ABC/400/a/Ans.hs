{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [a] <- getInts
  let (q, r) = 400 `divMod` a
  print $
    if r == 0
      then q
      else -1
