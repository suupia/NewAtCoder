{-# LANGUAGE CPP #-}
import Control.Monad
import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV
import qualified Data.Vector.Algorithms.Search as VAS

lowerBound :: (PrimMonad m, Ord a) => a -> V.Vector a -> m (Maybe a)
lowerBound x vec = do
  mvec <- V.thaw vec  -- イミュータブルなベクターを可変ベクターに変換
  idx <- VAS.binarySearch mvec x
  if idx < MV.length mvec
    then Just <$> MV.read mvec idx
    else return Nothing


getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


getId as bs (p, q) = (lowerBound p as, lowerBound q bs)


main :: IO ()
main = do
  [w, h] <- getInts
  [n] <- getInts 
  pqs <- replicateM n $ do
    [p, q] <- getInts
    pure (p, q)
  [a] <- getInts
  as <- V.fromList <$> getInts
  [b] <- getInts
  bs <- V.fromList <$> getInts
 
  let ids = map (getId as bs) pqs
  let !_ = dbg ids

  return ()

