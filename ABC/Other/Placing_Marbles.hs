main = getLine >>= print . length . filter (=='1')
-- filter は第一引数に条件を指定し、第二引数にリストを指定することで、リストの中から条件を満たす値だけを抜き出せる関数
-- filter (=='1') "1foo2bar1hoge31415" == "1111"