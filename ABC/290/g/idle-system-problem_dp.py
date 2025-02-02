N = int(input())
P = 99 / 100
Q = 1 / 100

dp = [[0.0] * (N + 1) for _ in range(N + 1)]
# dp[i][j]: 初期値がi個で現在j個持っている状態からN個になるまでの操作回数の期待値

# 初期化 
dp[N] = [0.0] * (N + 1)
for i in range(N + 1):
    dp[i][N] = 0

# Pull DP
for i in reversed(range(N)):
    for j in reversed(range(i, N)):
        dp[i][j] = P * (dp[i][j + 1] + 1) + Q * (dp[i + 1][i + 1] + 1)

print(dp[0][0])
