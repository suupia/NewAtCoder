#include <stdio.h>
#include <stdlib.h>
#include <bits/stdc++.h>
#include <atcoder/all>
using namespace std;
using mint = atcoder::modint998244353;
const int INF = 1<<30;
const long long INFL = 1LL<<60LL;

int main() {
    int n,k;
    cin >> n >> k;
    string s;
    cin >> s;

    // 愚直にシミュレーションする
    int ans = 0;
    string t = string(k, 'O');
    for(int i = 0; i<n-k+1; i++) {
        if(s.substr(i, k) == t) {
            ans++;
            // Xで置き換える
            for(int j = 0; j<k; j++) {
                s[i+j] = 'X';
            }
        }
    }
    cout << ans << endl;
    
    return 0;
}