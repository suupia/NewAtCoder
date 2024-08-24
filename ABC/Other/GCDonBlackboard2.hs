
import Control.Monad

-- main = do
--     n <- getLine
--     list <- map read . words <$> getLine
--     print $ blackboradGCD list


-- allGCD list  = foldr gcd (head list ) list

-- deleteK k list = (take k list) ++ (drop (k+1) list )

-- deletedList' list 0 = deleteK 0 list : []
-- deletedList' list k =  (deleteK k list) :   deletedList list (k-1)

-- deletedList list = deletedList' list (length list -1)
