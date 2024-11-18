def main():
    n = int(input())
    as_list = list(map(int, input().split()))
    
    # 降順にソート
    as_list.sort(reverse=True)
    
    # グループ化して長さを計算
    anss = []
    i = 0
    while i < len(as_list):
        count = 1
        while i + count < len(as_list) and as_list[i] == as_list[i + count]:
            count += 1
        anss.append(count)
        i += count

    # 長さを n に揃える
    anss.extend([0] * (n - len(anss)))

    # 出力
    print("\n".join(map(str, anss)))

if __name__ == "__main__":
    main()