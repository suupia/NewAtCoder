import Control.Monad
import Data.List
main = do
    n <- readLn
    ds <- replicateM n readLn
    --重複を取り除いて、リストの要素を数える
    print $ length $ group $ sort (ds :: [Integer])

