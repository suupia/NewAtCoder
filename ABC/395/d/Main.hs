{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.IntMap.Strict qualified as IM
import Data.HashMap.Strict qualified as HM

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Main --}

main :: IO ()
main = do
  [n, q] <- getInts
  qs <- replicateM q getInts
  let initPToN = IM.fromList $ zip [1..n] [1..n] :: IM.IntMap Int 
  let initNtoPs = HM.fromList $ zip [1..n] (map (\i -> HM.singleton i True) [1..n]) :: HM.HashMap Int (HM.HashMap Int Bool)

  foldM_ (\(pToN :: IM.IntMap Int, nToPs :: HM.HashMap Int (HM.HashMap Int Bool)) query -> do
    case query of
      [1, aP, bN] -> do
        let aN = IM.findWithDefault (-1) aP pToN
        let temp = nToPs HM.! aN nToPs
        let nToPs' = HM.insert aN ((nToPs HM.! aN nToPs) `HM.delete` aP)
        return (IM.insert aP bN pToN, nToPs')
      [2, aN, bN] -> do
        let aPs = HM.elems (nToPs HM.! aN)
        let pToN' = foldl' (\acc p -> IM.insert p bN acc) pToN aPs
        return (pToN', HM.insert bN aN nToPs)
      [3, aP] -> do
        let aN = IM.findWithDefault (-1) aP pToN
        print aN
        return (pToN, nToPs)
      _ -> error "Invalid")
    (initPToN, initNtoPs) qs 
  print n
