N, M = map(int, input().split())  # N: 区間の数、M: rとlの最大値

# m は l を固定したときに OK な最大の r を格納するリスト
# 初期値として M+1 を設定しておくことで、どの範囲にも含まれない r を仮置き
m = [M+1] * (M+1)  

# 各区間 [L_i, R_i] を処理し、l を固定したときの OK な最大の r を記録
for _ in range(N):
    a, b = map(int, input().split())  # 区間の始まり a と終わり b を入力
    m[a] = min(m[a], b)  # 同じ l に対して、最小の R_i で上書きすることで制約を満たす

# m[i] を右から左に走査し、m[i+1] との最小値をとることで、l ごとに OK な r を調整
for i in range(M-1, 0, -1):
    m[i] = min(m[i], m[i+1])  # この操作で m[i] が OK な最大の r に更新される

# 結果を格納する変数
ans = 0

# 各 l に対して OK な r の範囲を集計
for l in range(1, M+1):
    ans += m[l] - l  # OK な (l, r) の個数を加算

print(ans)