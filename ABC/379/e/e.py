# 入力を受け取る
n = int(input())
s = input()

# 各桁を整数に変換してリストに格納
digits = [int(c) for c in s]

# 結果を格納する変数
ans = 0
prev = 0

# 各桁に対して計算を行い、累積結果を求める
for i in range(n):
    di = digits[i]
    val = prev * 10 + di * (i + 1)  # 計算
    ans += val
    prev = val  # 次の計算のために更新

# 結果を出力
print(ans)