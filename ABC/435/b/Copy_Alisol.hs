import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char
import Data.List
readInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine
main = do
  [n]<-readInts
  a<-readInts
  print $ length [[]|x<-[0..n-1],y<-[1..n-x],let z = take y $ drop x a,null [[] |z0<-z,mod (sum z) z0 == 0]]
