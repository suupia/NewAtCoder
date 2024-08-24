-- import Control.Monad
-- import Data.List
--コンパイルエラーが出た　error: too many decimal points in number
-- main = do
--     [n, y] <- map read . words <$> getLine
--     let ans = [[u,v,w]| u <- [0..], v <- [0..], w <- [0..],u+v+w == n, 10000*u+5000*v+1000*w == y ]
--     --print $ length [() | u <- [0..], v <- [0..], w <- [0..], 10000*u+5000*v+1000*w == y ]
--     putStrLn $ unwords $ map show $ if null ans then [-1, -1, -1] else head ans


main = do
 a <- readLn
 b <- readLn
 c <- readLn
 x <- readLn
 print $ length [() | u <- [0..a], v <- [0..b], w <- [0..c], 500*u+100*v+50*w == x]


-- #include <iostream>
-- using namespace std;

-- int main() {
-- 	int N, Y; cin >> N >> Y;

-- 	for (int i = 0; i <= N; i++) {
-- 		for (int l = 0; l <= N; l++) {
-- 			if ((N - i - l >= 0) && (10000 * i + 5000 * l + 1000 * (N - i - l) == Y)) {
-- 				cout << i << " " << l << " " << N - i - l << "\n";
-- 				//while (1) {}
-- 				return 0;
-- 			}
-- 		}
-- 	}
-- 	cout << -1 << " " << -1 << " " << -1 << "\n";
-- 	//while (1) {}
-- 	return 0;
-- }