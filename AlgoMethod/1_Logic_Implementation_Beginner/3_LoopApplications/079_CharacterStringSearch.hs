import qualified Data.ByteString.Char8 as BS

main :: IO ()
main = do
    s <- BS.getLine
    t <- BS.getLine
    putStrLn $ ys $ BS.isInfixOf t s

ys :: Bool -> String
ys flag = if flag then "Yes" else "No"
