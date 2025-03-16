-- main=interact$f.map read.words;f x|and$zipWith(<)x$tail x="Yes"|otherwise="No"
-- main=interact$f.map read.words;f(n:l)|and$zipWith(<)l$tail l="Yes"|0<n="No"
main=interact$f.map read.words;f(n:l)|and$zipWith(<)l$tail l="Yes"|0<n="No"
