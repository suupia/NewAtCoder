
import Control.Monad
import qualified Data.ByteString.Char8 as BS

main = do
    n <- getLine
    --list <- map read . words <$> getLine
    list <- map (read . BS.unpack).BS.words <$> BS.getLine
    print $ result list

result xs = maximum $ zipWith gcd (scanl gcd 0 xs) (tail $ scanr gcd 0 xs) 