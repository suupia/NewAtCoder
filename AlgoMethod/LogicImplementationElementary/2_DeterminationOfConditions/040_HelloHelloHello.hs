import Control.Monad (replicateM_)

main :: IO ()
main = replicateM_ 10 (putStrLn "Hello")

main' = mapM_ (\_ -> putStrLn "Hello") [1..10] 