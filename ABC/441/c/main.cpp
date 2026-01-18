#include <iostream>
#include <vector>
#include <string>
#include <algorithm>

using namespace std;

int main() {
    ios::sync_with_stdio(false);
    cin.tie(nullptr);

    int N;
    cin >> N;
    string S;
    cin >> S;

    // dp[i][0]: 右端 r < i で条件 A > B を満たしている部分文字列の総数
    // dp[i][1]: 右端 r = i で条件 A > B を満たしている左端 l の個数
  //
    vector<vector<long long>> dp(N + 1, vector<long long>(2, 0));

    // 累積和 (A-B) の履歴を保存するベクトル（二分探索用）
    // 最初に空文字列の状態(累積和0)を入れておく
    vector<int> history;
    history.push_back(0);

    int current_sum = 0;

    for (int i = 1; i <= N; ++i) {
        char c = S[i - 1];
        
        // 1. 以前のステップで確定したものはそのまま引き継ぐ
        dp[i][0] = dp[i - 1][0] + dp[i - 1][1];

        if (c == 'A') {
            current_sum++;
            // 文字が 'A' の場合、累積和が増えるため、
            // 新たに A > B となる境界を二分探索で探す
            // 昇順にソートされた状態を維持するために、挿入位置を探してカウント
            auto it = lower_bound(history.begin(), history.end(), current_sum);
            dp[i][1] = distance(history.begin(), it);
            
            // history に現在の和を追加（ソート順を維持）
            history.insert(it, current_sum);
        }
        else if (c == 'B') {
            current_sum--;
            // 文字が 'B' の場合、A > B を満たす l の数は減少する
            // 以前の状態から、現在の和が過去のどの累積和よりも大きいかを二分探索
            auto it = lower_bound(history.begin(), history.end(), current_sum);
            dp[i][1] = distance(history.begin(), it);
            
            // history に現在の和を追加（ソート順を維持）
            history.insert(it, current_sum);
        }
        else { // c == 'C'
            // 文字が 'C' の場合、A-B の差は変わらない
            // 右端が1つ右にずれるだけなので、前回の r=i-1 の時の個数と同じ
            dp[i][1] = dp[i - 1][1];
            
            // history に現在の和を追加
            auto it = lower_bound(history.begin(), history.end(), current_sum);
            history.insert(it, current_sum);
        }
    }

    // 最終的な答えは、全ての右端位置における「条件を満たす数」の合計
    cout << dp[N][0] + dp[N][1] << endl;

    return 0;
}
