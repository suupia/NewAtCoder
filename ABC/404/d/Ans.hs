Explorer            3       b/Ans.hs  1      ▕     c/Main.hs  13  1    󰅖 ▕     c/Ans.hs  10      ▕    d/Main.hs  4     ▕▎    d/Ans.hs  1    
     󰉋 389                   │  Ans.hs   main 
     󰉋 390                   │┆   1 import Control.Monad (replicateM)
     󰉋 391                   │┆   2 import Data.ByteString.Char8 qualified as BS
     󰉋 392                   │┆   3 import Data.Char (isSpace)
     󰉋 393                   │┆   4 import Data.List (unfoldr)
     󰉋 394                   │┆   5 import Data.Vector.Unboxed qualified as V
     󰉋 395                   │┆   6
     󰉋 397                   │┆   7 getInts :: IO [Int]
     󰉋 398                   │┆   8 getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine
     󰉋 399                   │┆   9
     󰉋 400                   │┆  10 main :: IO ()
     󰉋 402                   │┆  11 main = do
      U 404                 │┆  12 ▏ ▏ [n, m] <- getInts
       󰉋 ◌ .stack-work       │┆  13 ▏ ▏ csList <- getInts
        U a                 │┆  14 ▏ ▏ let cs = V.fromList csList
         󰉋 U test            │┆  15 ▏ ▏
          U Ans.hs          │┆  16 ▏ ▏ animalZoosList <- replicateM m $ do
          U Main.hs         │  17 ▏ ▏ ▏ ▏ (k:rest) <- getInts     ■ Defined but not used: ‘k’
          U Oceajigger.hs   │┆  18 ▏ ▏ ▏ ▏ return $ V.fromList rest
          U Re1.hs          │┆  19 ▏ ▏
          U Re2.hs          │┆  20 ▏ ▏ let zooCombinations = replicateM n [0,1,2]
          U Re3.hs          │┆  21 ▏ ▏
        U b                 │┆  22 ▏ ▏ let isValid visitsVec =
         󰉋 U test            │┆  23 ▏ ▏ ▏ ▏ ▏ ▏ all (\zoos -> V.sum (V.map (\zoo -> visitsVec V.! (zoo - 1)) zoos) >= 2) animalZoosList
          U Ans.hs          │┆  24 ▏ ▏ ▏ ▏
          U Main.hs         │┆  25 ▏ ▏ ▏ ▏ totalCost visitsVec =
           U Oceajigger.hs   │┆  26 ▏ ▏ ▏ ▏ ▏ ▏ V.sum $ V.imap (\i count -> count * (cs V.! i)) visitsVec
           U Re1.hs          │┆  27 ▏ ▏
           U Re2.hs          │┆  28 ▏ ▏ let visitVectors = map V.fromList zooCombinations
           U Re3.hs          │┆  29 ▏ ▏ ▏ ▏ validCosts = [totalCost visits | visits <- visitVectors, isValid visits]
        U c                 │┆  30 ▏ ▏
         󰉋 U test            │┆  31 ▏ ▏ print (minimum validCosts)
          U Ans.hs          │~
          U Main.hs         │~
           U Oceajigger.hs   │~
           U Re1.hs          │~
