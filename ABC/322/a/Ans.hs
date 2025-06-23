import Data.List

main :: IO ()
main = do
  _ <- getLine
  s <- getLine
  let ans = maybe (-1) (+1) $ findIndex ("ABC" `isPrefixOf`) (tails s)
  print ans
