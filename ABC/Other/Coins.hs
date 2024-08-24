main = do
 a <- readLn
 b <- readLn
 c <- readLn
 x <- readLn
 print $ length [() | u <- [0..a], v <- [0..b], w <- [0..c], 500*u+100*v+50*w == x]

 --C#で書くと３重ループが出てきてしまう！
 
--  using System;
-- class Program
-- {
--     static void Main()
--     {
--         int a = int.Parse(Console.ReadLine());
--         int b = int.Parse(Console.ReadLine());
--         int c = int.Parse(Console.ReadLine());
--         int x = int.Parse(Console.ReadLine());

--         int count = 0;
--         for (int u = 0; u <= a; u++)
--         {
--             for (int v = 0; v <= b; v++)
--             {
--                 for (int w = 0; w <= c; w++)
--                 {
--                     if (500 * u + 100 * v + 50 * w == x)
--                     {
--                         count++;
--                     }
--                 }
--             }
--         }
--         Console.WriteLine(count);
--     }
-- }
