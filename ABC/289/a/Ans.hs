
import Data.Char;import Data.Bits;main :: IO ();main = getLine >>= putStrLn . map (intToDigit . (.&. 1) . complement . digitToInt) 
