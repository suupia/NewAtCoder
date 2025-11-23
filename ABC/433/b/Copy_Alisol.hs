import           Control.Monad
import           Data.Array.Unboxed
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
readInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main = do
  [n]<-readInts
  v<-readInts
  let a = listArray @UArray (1,n) v
  mapM print [f a x|x<-[1..n]]

f a x
 | null a0 = -1
 | otherwise = maximum a0
 where
  a0 = [v|v<-[1..x],a!v>a!x]
