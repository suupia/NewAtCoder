N = 8
S = [input() for _ in range(N)]
ans = 0
for i in range(N):
    for j in range(N):
        ok = 1
        for ii in range(N):
            ok &= S[ii][j] == '.'
        for jj in range(N):
            ok &= S[i][jj] == '.'
        ans += ok
print(ans)