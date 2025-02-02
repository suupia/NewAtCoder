{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- 畳み込みDP
-- 時間的遷移時に、状態空間が前の状態を引き継ぐ (accum)
-- ex) accumDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumDP ::
  ( IArray a e,
    Ix v,
    Eq e,
    Show e,
    Show v,
    Show (a v e),
    Foldable t
  ) =>
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数 f v / x をみて v の次の遷移可能性を返す
  (e -> e' -> e) -> -- 緩和の二項演算
  e -> -- 初期値 (0, minBound, maxBound, False など)
  (v, v) -> -- 状態空間の下界、上界
  [(v, e')] -> -- 開始時点の状態
  t x -> -- 入力 (時間遷移)
  a v e -- Array or UArray
accumDP f op initial (l, u) v0s xs = do
  let dp = accumArray op initial (l, u) v0s
  foldl' transition dp xs
  where
    transition dp x =
      accum op dp
        $ concatMap (filter (inRange (bounds dp) . fst) . (`f` x)) (assocs dp)
      where
        !_ = dbg ("dp", filter ((/= initial) . snd) $ assocs dp)

{-- Main --}

-- 与えられた dp 配列から最適な組み合わせを探す関数
maximizeVitaminIntake :: Int -> Array Int Int -> Array Int Int -> Array Int Int -> Int
maximizeVitaminIntake x dp1Max dp2Max dp3Max = go x (0, 0, 0)
  where
    go 0 (s1, s2, s3) = minimum [dp1Max ! s1, dp2Max ! s2, dp3Max ! s3]
    go remaining (s1, s2, s3) =
        let values = [(dp1Max ! s1, (s1 + 1, s2, s3)),
                      (dp2Max ! s2, (s1, s2 + 1, s3)),
                      (dp3Max ! s3, (s1, s2, s3 + 1))]
            (_, nextS) = minimum values
        in go (remaining - 1) nextS


f [] _ = []
f (x:xs) cur = max x cur : f xs (max x cur)

main :: IO ()
main = do
  [n, x] <- getInts
  infos <- replicateM n $ do
    [v, a, c] <- getInts
    return (v, a, c)

--   let dp1 = accumDP @Array f max (-1::Int) (0, x) [(0,0)] infos 
--         where
--           f (accCalory, accViA) (viType, vi, calory) 
--             | accCalory == -1 = [] 
--             | otherwise = 
--               case viType of
--                 1 -> if accCalory + calory <= x then [(accCalory + calory, accViA + vi), (accCalory, accViA)] else [(accCalory, accViA)]
--                 2 -> [(accCalory, accViA)] 
--                 3 -> [(accCalory, accViA)] 
--                 _ -> error "invalid viType"
--   let dp2 = accumDP @Array f max (-1::Int) (0, x) [(0,0)] infos 
--         where
--           f (accCalory, accVi) (viType, vi, calory) 
--             | accCalory == -1 = [] 
--             | otherwise = 
--               case viType of
--                 1 -> [(accCalory, accVi)] 
--                 2 -> if accCalory + calory <= x then [(accCalory + calory, accVi + vi), (accCalory, accVi)] else [(accCalory, accVi)]
--                 3 -> [(accCalory, accVi)] 
--                 _ -> error "invalid viType"
--   let dp3 = accumDP @Array f max (-1::Int) (0, x) [(0,0)] infos 
--         where
--           f (accCalory, accVi) (viType, vi, calory) 
--             | accCalory == -1 = [] 
--             | otherwise = 
--               case viType of
--                 1 -> [(accCalory, accVi)]
--                 2 -> [(accCalory, accVi)] 
--                 3 -> if accCalory + calory <= x then [(accCalory + calory, accVi + vi), (accCalory, accVi)] else [(accCalory, accVi)] 
--                 _ -> error "invalid viType"
  let dp = accumDP @Array transistion max (listArray @Array (0, 2) [-1,-1,-1]) (0, x) [(0, listArray (0, 2) [0, 0, 0])] infos 
        where
          transistion (accCalory, accVi) (viType, vi, calory) 
            | accVi ! 0 == -1 && accVi ! 1 == -1 && accVi ! 2 == -1 = []
            | otherwise = 
              case viType of
                1 -> if accCalory + calory <= x then [(accCalory + calory, listArray (0, 2) [(accVi ! 0) + vi, accVi ! 1, accVi ! 2]), (accCalory, accVi)] else [(accCalory, accVi)]
                2 -> if accCalory + calory <= x then [(accCalory + calory, listArray (0, 2) [accVi ! 0, (accVi ! 1) + vi, accVi ! 2]), (accCalory, accVi)] else [(accCalory, accVi)]
                3 -> if accCalory + calory <= x then [(accCalory + calory, listArray (0, 2) [accVi ! 0, accVi ! 1, (accVi ! 2) + vi]), (accCalory, accVi)] else [(accCalory, accVi)]
                _ -> error "invalid viType"

  let dp1 = listArray @Array (bounds dp) $ map (! 0) $ elems dp 
      dp2 = listArray @Array (bounds dp) $ map (! 1) $ elems dp 
      dp3 = listArray @Array (bounds dp) $ map (! 2) $ elems dp 
  
  let dp1Max = listArray (bounds dp1) $ f (elems dp1) (dp1 ! 0)
  let dp2Max = listArray (bounds dp2) $ f (elems dp2) (dp2 ! 0) 
  let dp3Max = listArray (bounds dp3) $ f (elems dp3) (dp3 ! 0) 

  when (x < 100) $ do
    let !_ = dbg ("dp1", elems dp1)
    let !_ = dbg ("dp2", elems dp2)
    let !_ = dbg ("dp3", elems dp3)
    let !_ = dbg ("---")
    let !_ = dbg ("dp1Max", elems dp1Max)
    let !_ = dbg ("dp2Max", elems dp2Max)
    let !_ = dbg ("dp3Max", elems dp3Max)
    return ()

  let result = maximizeVitaminIntake x dp1Max dp2Max dp3Max
  let ans = if result == -1 then 0 else result 

  print ans  
