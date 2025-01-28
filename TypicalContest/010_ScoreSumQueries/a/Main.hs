{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.Unboxed

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine


main :: IO ()
main = do
  n <- getInt
  infos <- replicateM n $ do
    [c, p] <- getInts
    return (c, p)
  q <- getInt
  queries <- replicateM q getInts
  let accum1 = listArray @UArray (0,n) $ scanl (\acc (c, p) -> if c == 1 then acc + p else acc) 0 infos
  let accum2 = listArray @UArray (0,n) $ scanl (\acc (c, p) -> if c == 2 then acc + p else acc) 0 infos
  forM_ queries $ \[l, r] -> do
    let n1 = accum1 ! r - accum1 ! (l - 1)
    let n2 = accum2 ! r - accum2 ! (l - 1)
    putStrLn $ unwords [show n1, show n2] 
