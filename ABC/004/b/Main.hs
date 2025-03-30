import Control.Monad (replicateM)

main :: IO ()
main = do
  grid <- replicateM 4 $ fmap words getLine
  let rotated = map reverse (reverse grid)
  mapM_ (putStrLn . unwords) rotated
