import qualified Data.ByteString.Char8 as BS

main :: IO ()
main = do
    strN <- BS.getLine
    let n = read $ BS.unpack strN :: Int
    let ls = [1..n]
    let ls' = filter ok ls
    mapM_ print ls'

ok :: Int -> Bool
ok num = let strN = show num
         in not ('4' `elem` strN || '9' `elem` strN)