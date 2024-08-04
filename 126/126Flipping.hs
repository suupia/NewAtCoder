import Control.Monad
import qualified Data.ByteString.Char8 as BS

main = do
    n <- getLine
    --list <- map read . words <$> getLine
    list <- map (read . BS.unpack).BS.words <$> BS.getLine
    print $ result list

result list = if(isEven $ length $ minusFilter list)
              then evenFunc list
              else oddFunc list

isEven n = if n `mod` 2 == 0
           then True
           else False

minusFilter list = filter (<0) list

absFunc  list = map abs list

evenFunc list = foldr (+) 0 (absFunc list)

oddFunc list = evenFunc list -2 * (minimum $ absFunc list)
