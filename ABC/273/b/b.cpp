#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

// 四捨五入処理を行う関数
long long roundDigit(long long n, int k) {
    long long divisor = (long long)pow(10, k); // 10^k を計算
    int mod_val = n / divisor % 10;             // 対象桁の数字を取得
    if (mod_val <= 4) {
        return n - n % (long long)(pow(10, k + 1)); // 切り下げ
    } else {
        return n  - n % (long long)(pow(10, k + 1)) + (long long)(pow(10, k + 1)); // 繰り上げ
    }
}

int main() {
    long long x;
    int k;
    cin >> x >> k;

    // 初期値 x に対して [0..k-1] の桁ごとに四捨五入
    for (int i = 0; i < k; ++i) {
        x = roundDigit(x, i);
    }

    cout << x << endl;
    return 0;
}