n = int(input())
a = []
for i in range(n):
    plane = []
    for j in range(n):
        plane.append(list(map(int, input().split())))
    a.append(plane)

s = [[[0 for _ in range(n + 1)] for _ in range(n + 1)] for _ in range(n + 1)]

# x方向の和をとる
for i in range(1, n + 1):
    for j in range(1, n + 1):
        for k in range(1, n + 1):
            s[i][j][k] = s[i - 1][j][k] + a[i - 1][j - 1][k - 1]

# y方向の和をとる
for i in range(1, n + 1):
    for j in range(1, n + 1):
        for k in range(1, n + 1):
            s[i][j][k] += s[i][j - 1][k]

# z方向の和をとる
for i in range(1, n + 1):
    for j in range(1, n + 1):
        for k in range(1, n + 1):
            s[i][j][k] += s[i][j][k - 1]

# クエリを処理する
q = int(input())
for _ in range(q):
    lx, rx, ly, ry, lz, rz = map(int, input().split())
    lx -= 1
    ly -= 1
    lz -= 1
    result = (s[rx][ry][rz] 
                - s[lx][ry][rz] 
                - s[rx][ly][rz] 
                - s[rx][ry][lz] 
                + s[lx][ly][rz] 
                + s[lx][ry][lz] 
                + s[rx][ly][lz] 
                - s[lx][ly][lz])
    print(result)
