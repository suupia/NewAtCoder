import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char
import Data.List
import qualified Data.Map.Strict as M
import Data.Array
readInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine
main = do
  [n]<-readInts
  p<-readInts
  q<-readInts
  -- let a = M.elems $ M.fromList $ zip q [1..n]
  let a = map snd $ sort $ zip q [1..n]
  let c = listArray (1,n) p
  let d = listArray (1,n) q
  putStrLn $ unwords $ [show (d ! (c ! x)) | x <- a]
