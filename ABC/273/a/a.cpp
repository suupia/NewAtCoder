#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

int f(int n) {
    return n == 0 ? 1 : n * f(n - 1);
}

int main() {
    int n;
    cin >> n;
    cout << f(n) << endl;
    return 0;
}
