import Control.Monad (forM_)

main :: IO ()
main = do
    forM_ [1..9] $ \m -> do
        putStrLn $ unwords [show (m * n) | n <- [1..9]]
