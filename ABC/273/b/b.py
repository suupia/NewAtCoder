def round_digit(n, k):
    # 指定した桁 (10^k) に基づいて数値 n を四捨五入する関数
    divisor = 10 ** k  # 10^k を計算
    mod_val = (n // divisor) % 10  # 対象桁の数字を取得
    if mod_val <= 4:
        return n - n % (10 ** (k + 1))  # 切り下げ
    else:
        return n - n % (10 ** (k + 1)) + (10 ** (k + 1))  # 繰り上げ

def main():
    # 入力を取得
    x, k = map(int, input().split())
    # 初期値 x に対して [0..k-1] の桁ごとに四捨五入
    for i in range(k):
        x = round_digit(x, i)
    print(x)

if __name__ == "__main__":
    main()