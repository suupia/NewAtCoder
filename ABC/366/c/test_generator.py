import os

def ensure_directory_exists(directory):
    if not os.path.exists(directory):
        os.makedirs(directory)

def input_test_case():
    ensure_directory_exists("c/test")  # プロジェクトのルートにtestディレクトリを作成
    n = int(2 * 1.5 * 10**5)
    with open("c/test/c/1.in", "w") as f:  # testディレクトリ内に1.inファイルを作成
        f.write(f"{n}\n")
        for i in range(n):
            f.write(f"1 {i}\n")  # クエリ1
            f.write("3\n")       # クエリ3

def output_test_case():
    ensure_directory_exists("c/test")  # プロジェクトのルートにtestディレクトリを作成
    n = int(1.5 * 10**5)
    with open("c/test/c/1.out", "w") as f:  # testディレクトリ内に1.outファイルを作成
        for i in range(1,n+1):
            f.write(f"{i}\n")  # 種類数

# テストケースの生成
input_test_case()
output_test_case()