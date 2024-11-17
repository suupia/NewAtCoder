#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

int main() {
    string n;
    cin >> n;
    ranges::sort(n);
    cout << (n == "122333" ? "Yes" : "No") << endl;
    
    return 0;
}