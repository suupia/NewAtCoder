from bisect import bisect_left

def main():
    # 入力
    h, w, start_row, start_col = map(int, input().split())
    n = int(input())
    
    row_map = {}
    col_map = {}
    
    for _ in range(n):
        x, y = map(int, input().split())
        if x not in row_map:
            row_map[x] = []
        if y not in col_map:
            col_map[y] = []
        row_map[x].append(y)
        col_map[y].append(x)
    
    # それぞれのmapをソート
    for key in row_map:
        row_map[key].sort()
    for key in col_map:
        col_map[key].sort()
    
    # クエリ
    q = int(input())
    queries = []
    for _ in range(q):
        c, l = input().split()
        queries.append((c, int(l)))
    
    # 処理
    cur_row, cur_col = start_row, start_col  # 1-indexed
    
    for c, l in queries:
        if c == 'U':
            if cur_col in col_map:  # 現在の列に壁がある場合
                vec = col_map[cur_col]
                it = bisect_left(vec, cur_row)  # 現在の行より上（小さい側）の壁を探索
                lb = 0
                if it > 0:
                    lb = vec[it - 1]
            else:
                lb = 0
            cur_row = max(cur_row - l, lb + 1)  # 下限を超えない範囲に制限
        elif c == 'D':
            if cur_col in col_map:  # 現在の列に壁がある場合
                vec = col_map[cur_col]
                it = bisect_left(vec, cur_row)  # 現在の行より下（大きい側）の壁を探索
                ub = h + 1
                if it < len(vec):
                    ub = vec[it]
            else:
                ub = h + 1
            cur_row = min(cur_row + l, ub - 1)  # 上限を超えない範囲に制限
        elif c == 'L':
            if cur_row in row_map:  # 現在の行に壁がある場合
                vec = row_map[cur_row]
                it = bisect_left(vec, cur_col)  # 現在の列より左（小さい側）の壁を探索
                lb = 0
                if it > 0:
                    lb = vec[it - 1]
            else:
                lb = 0
            cur_col = max(cur_col - l, lb + 1)  # 下限を超えない範囲に制限
        elif c == 'R':
            if cur_row in row_map:  # 現在の行に壁がある場合
                vec = row_map[cur_row]
                it = bisect_left(vec, cur_col)  # 現在の列より右（大きい側）の壁を探索
                ub = w + 1
                if it < len(vec):
                    ub = vec[it]
            else:
                ub = w + 1
            cur_col = min(cur_col + l, ub - 1)  # 上限を超えない範囲に制限
        
        # 現在の位置を出力
        print(cur_row, cur_col)

if __name__ == "__main__":
    main()
