#include <iostream>
#include <string>
#include <vector>
using namespace std;

int main() {
    int n;
    cin >> n;
    string s;
    cin >> s;

    // 各桁に位置を掛けたリストを作成
    vector<long long> a(n);
    for (int i = 0; i < n; ++i) {
        a[i] = (i + 1) * (s[i] - '0');  // 各桁の文字を整数に変換し、インデックス+1を掛ける
    }
    // 累積和を計算
    for (int i = 1; i < n; ++i) {
        a[i] += a[i - 1];
    }

    // 結果を格納する変数
    int i = 0;          // 現在の桁位置
    long long c = 0;    // 繰り上がり（キャリー）を保存
    vector<int> ans;  // 結果を格納するリスト

    // 桁ごとに処理を行う
    while (i < n || c > 0) {
        if (i < n) {
            // 右からi番目の累積和をキャリーに加える
            c += a[n - 1 - i];
        }
        // 現在の桁の値を結果に追加（1の位を追加）
        ans.push_back(c % 10);
        // キャリーを更新（10で割った整数部分を次に持ち越す）
        c /= 10;
        i++;
    }

    // 結果を逆順にして連結して出力（スペースなしで表示）
    for (auto it = ans.rbegin(); it != ans.rend(); ++it) {
        cout << *it;
    }
    cout << endl;

    return 0;
}
