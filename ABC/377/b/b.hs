import Control.Monad
import Data.List
import Data.ByteString.Char8 qualified as BS
import Data.Array.Unboxed (UArray, listArray)
import Data.Array.IArray ((!))

main = do 
  grid <- getCharGrid ((0, 0), (7, 7))
  -- #となっているマスの座標を取得
  rookPoss <- filterM (return . (== '#') . (grid !)) [(i, j) | i <- [0..7], j <- [0..7]]
  -- rookの存在する行と列を取得し重複を消す
  let attackedRows = nub $ map fst rookPoss
      attackedCols = nub $ map snd rookPoss
  -- rookの存在しない列と行の数を数える
  let notAttackedRows = [0..7] \\ attackedRows
      notAttackedCols = [0..7] \\ attackedCols
  let ans = length notAttackedRows * length notAttackedCols
  print ans

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)