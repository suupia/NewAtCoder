def generate_combinations(rs):
    if not rs:
        return [[]]
    else:
        return [[x] + xs for x in range(1, rs[0] + 1) for xs in generate_combinations(rs[1:])]

# 入力の取得
n, k = map(int, input().split())
rs = list(map(int, input().split()))

# 組み合わせの生成
result = generate_combinations(rs)
# print(f"Generated Combinations: {result}")  # デバッグ出力

# 条件を満たす組み合わせのフィルタリング
ans = [x for x in result if sum(x) % k == 0]
# print(f"Filtered Combinations: {ans}")  # デバッグ出力

# 結果の出力
for a in ans:
    print(' '.join(map(str, a)))

