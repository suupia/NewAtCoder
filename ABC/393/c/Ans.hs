import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.HashMap.Strict qualified as HM

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [_, m] <- getInts
  uvs <- replicateM m $ do
    [u, v] <- getInts
    return (u, v)

  let (_ , ans :: Int) = foldl' (\(hashMap, acc) (u, v) -> do
        let (u', v') = if u < v then (u, v) else (v, u)
        (if (u' == v') || HM.member (u', v') hashMap then
           (hashMap, acc + 1)
        else
           (HM.insert (u', v') (1 :: Int) hashMap, acc))
        ) (HM.empty, 0) uvs
  
  print ans 


