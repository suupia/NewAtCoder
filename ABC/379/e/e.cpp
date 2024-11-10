#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

int main() {
    int n;
    cin >> n;
    string s;
    cin >> s;

    vector<int> digits;
    for (char c : s){
        digits.push_back(c - '0'); // 文字を整数に変換してdigitsに追加
    }

    long long ans = 0LL;
    long long prev = 0LL;

    // 各桁に対して計算を行い、累積結果を求める
    for (int i = 0; i < n; ++i) {
        int di = digits[i];
        long long val = prev * 10LL + (long long)(di) * (long long)(i + 1);
        ans += val;
        prev = val;
    }
    
    cout << ans << endl;
    return 0;
}

//  オーバーフローする