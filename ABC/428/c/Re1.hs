import Control.Monad (replicateM_)
import Data.Char (isSpace)
import qualified Data.ByteString.Char8 as BS
import Data.Maybe (fromJust)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

main :: IO ()
main = do
  q <- getInt
  go q [0] [0]
  where
    go :: Int -> [Int] -> [Int] -> IO ()
    go 0 _ _ = return ()
    go n a b = do
      l <- BS.getLine
      let ws = BS.words l
      if head ws == BS.pack "1" then do
        let c = BS.head (ws !! 1)
            a' = (head a + if c == '(' then 1 else -1) : a
            b' = min (head b) (head a') : b
        putStrLn $ if head a' == 0 && head b' == 0 then "Yes" else "No"
        go (n - 1) a' b'
      else do
        let a' = tail a
            b' = tail b
        putStrLn $ if head a' == 0 && head b' == 0 then "Yes" else "No"
        go (n - 1) a' b'
