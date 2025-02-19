{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Maybe

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

{-- Main --}

main :: IO ()
main = do
  n <- getInt
  s <- getLine
  let cyclic = and . zipWith (==) s . cycle 
  putStrLn $ if cyclic "MF" || cyclic "FM" then "Yes" else "No"
