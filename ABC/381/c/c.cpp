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
    string s;
    cin >> n >> s;

    int ans = 0;
    for (int i = 0; i < n; i++) {
        if (s[i] != '/') continue;
        int d = 0;
        while (true) {
            int l = i - (d + 1);
            int r = i + (d + 1);
            if (!(0 <= l && l < n)) break;
            if (!(0 <= r && r < n)) break;
            if (s[l] != '1') break;
            if (s[r] != '2') break;
            d++;
        }
        ans = max(ans, 1 + d * 2);
    }
    cout << ans << endl;
    
    return 0;
}