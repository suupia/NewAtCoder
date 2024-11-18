#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;


int main() {
    // 入力
    int n;
    cin >> n;
    vector<int> as(n);
    for (int i = 0; i < n; ++i) {
        cin >> as[i];
    }
    // 降順にソート
    ranges::sort(as, greater<int>());
    // グループ化して長さを計算（map length $ group as に相当）
    vector<int> anss;
    for (size_t i = 0; i < as.size(); ) {
        int count = 1;
        while (i + count < as.size() && as[i] == as[i + count]) {
            ++count;
        }
        anss.push_back(count);
        i += count;
    }
    // 長さを n に揃える
    while (anss.size() < static_cast<size_t>(n)) {
        anss.push_back(0);
    }
    // 出力
    for (int ans : anss) {
        cout << ans << endl;
    }
    return 0;
}