{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char (isSpace)
import Data.List (unfoldr, foldl')
import Data.Maybe (fromJust)
import Debug.Trace (traceShow)
import Data.IntMap.Strict qualified as IM
import Data.HashMap.Strict qualified as HM

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> ()
dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> ()
dbg = const ()
#endif

-- コンテスト中に書きたかったコード
-- TLEする

main :: IO ()
main = do
  [n, q] <- getInts
  qs <- replicateM q getInts

  -- pigeon -> nest の対応 (最初は 鳩i -> 巣i)
  let initPToN = IM.fromList $ zip [1..n] [1..n]

  -- nest -> (pigeon の集合) の対応（ここでは HM.HashMap Int Bool で管理）
  let initNtoPs = HM.fromList $ 
                  zip [1..n] (map (`HM.singleton` True) [1..n])
  -- foldM で (pToN, nToPs) を更新しながらクエリを処理
  foldM_ (\(pToN, nToPs) query ->
    case query of

      -- 種類1: aP番目の鳩を、今いる巣から取り出し、巣 bN へ移動
      [1, aP, bN] -> do
        let aN = IM.findWithDefault (-1) aP pToN  -- 鳩 aP が現在いる巣
        -- 巣 aN と巣 bN に対応する "pigeon集合"
        let aPmap = fromJust $ HM.lookup aN nToPs
        let bPmap = fromJust $ HM.lookup bN nToPs
        -- 巣 aN からは aP を削除、巣 bN には aP を追加
        let aPmap' = HM.delete aP aPmap
        let bPmap' = HM.insert aP True bPmap
        -- nToPs を更新
        let nToPs' = HM.insert bN bPmap' $ HM.insert aN aPmap' nToPs
        -- pToN (鳩 -> 巣) の対応も更新
        let pToN' = IM.insert aP bN pToN
        return (pToN', nToPs')

      -- 種類2: 巣 aN と巣 bN の鳩を一斉に入れ替え
      [2, aN, bN] -> do
        let aPmap = fromJust $ HM.lookup aN nToPs
        let bPmap = fromJust $ HM.lookup bN nToPs
        -- いま巣 aN にいる鳩、bN にいる鳩を取得
        let aPs = HM.keys aPmap
        let bPs = HM.keys bPmap
        -- それぞれ pToN を書き換える (aN->bN, bN->aN へ)
        let pToN'  = foldl' (\acc p -> IM.insert p bN acc) pToN aPs
        let pToN'' = foldl' (\acc p -> IM.insert p aN acc) pToN' bPs
        -- nToPs 側はセットを単純に swap
        let nToPs' = HM.insert aN bPmap $ HM.insert bN aPmap nToPs
        return (pToN'', nToPs')

      -- 種類3: aP番目の鳩が今いる巣を出力
      [3, aP] -> do
        let aN = IM.findWithDefault (-1) aP pToN
        print aN
        return (pToN, nToPs)

      _ -> error "Invalid query"

    ) (initPToN, initNtoPs) qs

